(library (remote-server main)
  (export serve-forever)
  (import (chezscheme) (remote-server environment) (remote-server job) (remote-server libraries) (remote-server serving) (net) (net unix))

  (define three-hours 10800)

  (define one-day (make-time 'time-duration 0 86400))

  ;; Chez's own exit ends no program whose first thread waits in a call.
  (define end-process (begin (load-shared-object #f) (foreign-procedure "_exit" (int) void)))

  ;; The user's environment is asked for as the server starts, so that it
  ;; is there when the first program comes.
  (define (ask-for-environment! server)
    (let ([mutex (make-mutex)] [known (make-condition)] [environment #f] [known? #f] [shell (or (getenv "SHELL") "/bin/sh")])
      (set-user-environment!
        (lambda ()
          (with-mutex mutex
            (let wait () (unless known? (condition-wait known mutex) (wait)))
            environment)))
      (fork-thread
        (lambda ()
          (let ([found (guard (c [#t #f]) (shell-environment shell 10))])
            (with-mutex mutex
              (set! environment found)
              (set! known? #t)
              (condition-broadcast known))
            (unless found
              (server-notice! server
                (format "~a, started as at a login, told no environment within 10 seconds, so programs there get only what ssh gives" shell))))))))

  (define (keep-used! program library-folders)
    (for-each mark-used! (cons program (library-folders)))
    (sleep one-day)
    (keep-used! program library-folders))

  (define (serve-forever program socket-path)
    (define (leave)
      (for-each (lambda (ending) (delete-file (string-append (path-root socket-path) ending))) '(".socket" ".lock" ".log"))
      (end-process 0))
    (let*-values ([(listener) (unix-listen socket-path)]
                  [(install-libraries! library-folders) (make-library-installer (libraries-of program) program)]
                  [(server) (make-server leave clock-with-sleep install-libraries!)])
      (ask-for-environment! server)
      (fork-thread (lambda () (end-when-abandoned server three-hours)))
      (fork-thread (lambda () (clean-old! program)))
      (fork-thread (lambda () (keep-used! program library-folders)))
      (let accept ()
        (let ([s (socket-accept listener)])
          (define (close)
            (guard (c [#t (void)]) (socket-shutdown! s)))
          (fork-thread
            (lambda ()
              (serve-connection! server (lambda () (socket-receive s 65536)) (lambda (bytes) (socket-send s bytes)) close)
              (guard (c [#t (void)]) (socket-close! s)))))
        (accept)))))
