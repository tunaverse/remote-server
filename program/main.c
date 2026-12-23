#define _GNU_SOURCE
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>
#include "scheme.h"

extern const struct { const char *name; void *address; } symbols[];
extern char petite_start[], petite_end[], scheme_start[], scheme_end[], server_start[], server_end[];

/* A static program has no dynamic linker, so a library that looks its C
   procedures up finds them in a table. */
void *dlopen(const char *name, int flags) { (void)name; (void)flags; return (void *)symbols; }
int dlclose(void *handle) { (void)handle; return 0; }
char *dlerror(void) { return "not in this program"; }
void *dlsym(void *restrict handle, const char *restrict name) {
  (void)handle;
  for (int i = 0; symbols[i].name; i++)
    if (!strcmp(symbols[i].name, name)) return symbols[i].address;
  return 0;
}

static char folder[64], socket_path[160], lock_path[160], log_path[160];

static int refuse(const char *what) {
  printf("failed %s: %s\n", what, strerror(errno));
  return 1;
}

/* /tmp is anyone's to write, so a folder that another user made there
   first, or can reach, is refused, as tmux refuses it. */
static int own_folder(void) {
  struct stat s;
  snprintf(folder, sizeof folder, "/tmp/tuna-%u", (unsigned)getuid());
  if (mkdir(folder, 0700) < 0 && errno != EEXIST) return 0;
  if (lstat(folder, &s) < 0) return 0;
  if (!S_ISDIR(s.st_mode) || s.st_uid != getuid() || (s.st_mode & 077)) {
    errno = EPERM;
    return 0;
  }
  return 1;
}

static int connected(void) {
  struct sockaddr_un address = { .sun_family = AF_UNIX };
  int s = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
  strcpy(address.sun_path, socket_path);
  if (s >= 0 && connect(s, (struct sockaddr *)&address, sizeof address) == 0) return s;
  if (s >= 0) close(s);
  return -1;
}

/* Two logins may come at once, and only the holder of the lock serves. */
static int serve(const char *program) {
  int lock = open(lock_path, O_RDWR | O_CREAT | O_CLOEXEC, 0600);
  int log = open(log_path, O_WRONLY | O_CREAT | O_APPEND, 0600);
  int nothing = open("/dev/null", O_RDWR);
  if (lock < 0 || flock(lock, LOCK_EX | LOCK_NB) < 0 || log < 0 || nothing < 0) return 1;
  setsid();
  chdir("/");
  dup2(nothing, 0);
  dup2(nothing, 1);
  dup2(log, 2);
  unlink(socket_path);
  umask(077);
  const char *arguments[] = { program, socket_path, 0 };
  Sscheme_init(0);
  Sregister_boot_file_bytes("petite", petite_start, petite_end - petite_start);
  Sregister_boot_file_bytes("scheme", scheme_start, scheme_end - scheme_start);
  Sregister_boot_file_bytes("server", server_start, server_end - server_start);
  Sbuild_heap(program, 0);
  return Sscheme_start(2, arguments);
}

struct copy { int from, to; };

/* Either end's close ends the whole program, and with it the login. */
static void *copy(void *argument) {
  struct copy *c = argument;
  static __thread char bytes[65536];
  for (;;) {
    ssize_t n = read(c->from, bytes, sizeof bytes);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) exit(0);
    for (ssize_t at = 0; at < n;) {
      ssize_t written = write(c->to, bytes + at, n - at);
      if (written < 0 && errno == EINTR) continue;
      if (written <= 0) exit(0);
      at += written;
    }
  }
}

int main(int argc, char *argv[]) {
  signal(SIGPIPE, SIG_IGN);
  if (argc != 3 || strcmp(argv[1], "connect") || !*argv[2] || strlen(argv[2]) > 64 || strspn(argv[2], "0123456789abcdef") != strlen(argv[2])) {
    fprintf(stderr, "usage: %s connect ID, where ID is hexadecimal digits\n", argv[0]);
    return 2;
  }
  setvbuf(stdout, 0, _IOLBF, 0);
  if (!own_folder()) return refuse(folder);
  snprintf(socket_path, sizeof socket_path, "%s/%s.socket", folder, argv[2]);
  snprintf(lock_path, sizeof lock_path, "%s/%s.lock", folder, argv[2]);
  snprintf(log_path, sizeof log_path, "%s/%s.log", folder, argv[2]);
  int s = connected();
  if (s < 0) {
    pid_t child = fork();
    if (child < 0) return refuse("fork");
    if (child == 0) _exit(serve(argv[0]));
    for (int tries = 0; s < 0 && tries < 4000; tries++) {
      usleep(5000);
      s = connected();
    }
    if (s < 0) return refuse(socket_path);
  }
  puts("ready");
  fflush(stdout);
  struct copy in = { 0, s }, out = { s, 1 };
  pthread_t thread;
  if (pthread_create(&thread, 0, copy, &in)) return refuse("pthread_create");
  copy(&out);
}
