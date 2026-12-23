(library (remote-server main)
  (export serve-forever)
  (import (chezscheme) (remote-server serving) (net) (net unix))

  (define three-hours 10800)

  ;; Chez's own exit ends no program whose first thread waits in a call.
  (define end-process (begin (load-shared-object #f) (foreign-procedure "_exit" (int) void)))

  (define (serve-forever socket-path)
    (define (leave)
      (for-each (lambda (ending) (delete-file (string-append (path-root socket-path) ending))) '(".socket" ".lock" ".log"))
      (end-process 0))
    (let ([listener (unix-listen socket-path)] [server (make-server leave)])
      (fork-thread (lambda () (end-when-abandoned server three-hours)))
      (let accept ()
        (let ([s (socket-accept listener)])
          (define (close)
            (guard (c [#t (void)]) (socket-shutdown! s)))
          (fork-thread
            (lambda ()
              (serve-connection! server (lambda () (socket-receive s 65536)) (lambda (bytes) (socket-send s bytes)) close)
              (guard (c [#t (void)]) (socket-close! s)))))
        (accept)))))
