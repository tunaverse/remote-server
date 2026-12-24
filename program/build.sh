#!/bin/sh
# Runs in the build image; make server runs it. Writes /build/tuna-remote-server.
set -e
chez=/chez/ta6le
mkdir -p /build /libraries
cp -r /libraries-in/. /libraries
# Layouts written where the libraries came from are another C library's.
rm -rf /libraries/chez-host/src/build /libraries/chez-net/src/net/build /libraries/chez-process/build /libraries/chez-process/src/process/*.so
make -s -C /libraries/chez-host layout LAYOUT=src/build/host/layout.ss
make -s -C /libraries/chez-net layout LAYOUT=src/net/build/net/layout.ss
make -s -C /libraries/chez-process OBJ=. CFLAGS=-O2 src/process/libchez-process.so
scheme -q --script /source/program/build.ss
cd /build
cp $chez/boot/ta6le/petite.boot $chez/boot/ta6le/scheme.boot .
cp /source/program/boot.S .
process="/libraries/chez-process/src/process/shim.c /libraries/chez-process/src/process/system-linux.c"
names="$(cat /source/program/names.txt) $(sed -n 's/^EXPORT .*[ *]\(chez_process[a-z_]*\)(.*/\1/p' $process)"
{ echo 'const struct { const char *name; void *address; } symbols[] = {'
  for name in $names; do echo "{\"$name\", (void *)$name},"; done
  echo '{0, 0}};'; } > entries.c
for name in $names; do echo "extern int $name();"; done > symbols.c
cat entries.c >> symbols.c
gcc -w -fno-builtin -std=gnu11 -Os -c symbols.c
gcc -O2 -Wall -std=gnu11 -c $process
gcc -O2 -Wall -std=gnu11 -I$chez/boot/ta6le -c /source/program/main.c
gcc -c boot.S
gcc -static -no-pie -s -Wl,-z,stack-size=8388608 -o tuna-remote-server main.o symbols.o shim.o system-linux.o boot.o \
  $chez/boot/ta6le/libkernel.a $chez/lz4/lib/liblz4.a $chez/zlib/libz.a -lm
