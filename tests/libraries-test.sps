(import (chezscheme) (test) (remote-server libraries) (only (host) host-set-modified-time!))

(define (days-old path) (quotient (- (time-second (current-time 'time-utc)) (time-second (file-modification-time path))) 86400))

(define folder "build/installed")
(system (string-append "rm -rf " folder))

(test "what is installed is marked as used from another thread than the one that installed it, so that a server up for a month keeps it"
  (let-values ([(install! library-folders) (make-library-installer folder (getenv "SCHEME"))] [(mutex) (make-mutex)] [(done) (make-condition)] [(marked?) #f])
    ;; As the server's threads are: the one that marks is there first.
    (define (on-a-thread thunk)
      (with-mutex mutex
        (fork-thread (lambda () (thunk) (with-mutex mutex (set! marked? #t) (condition-broadcast done))))
        (let wait () (unless marked? (condition-wait done mutex) (wait)))
        (set! marked? #f)))
    (on-a-thread (lambda () (install! '((library (kept a) (export a) (import (chezscheme)) (define a 1))) '((kept a)))))
    (let ([folders (library-folders)])
      (check-equal? 1 (length folders))
      (check-equal? (map path-last folders) (directory-list folder))
      (host-set-modified-time! (car folders) (- (time-second (current-time 'time-utc)) (* 31 86400)))
      (check-equal? 31 (days-old (car folders)))
      (on-a-thread (lambda () (for-each mark-used! (library-folders))))
      (check-equal? 0 (days-old (car folders))))))
