;; A line between both ends of the link in one process: pipes that delay
;; what they carry, or hold it back while the line is cut.
(library (line)
  (export faster now pause random-bytes make-pipe pipe-put! pipe-close! pipe-take! install-in-memory! longest-stall
          random-troubles make-line line-put! line-end!)
  (import (chezscheme) (remote-server serving))

  ;; The seconds of a test pass this many times as fast as the clock's.
  (define faster 25)

  (define (now)
    (let ([t (current-time 'time-monotonic)]) (* faster (+ (time-second t) (/ (time-nanosecond t) 1e9)))))

  (define (pause seconds) (sleep (make-time 'time-duration (exact (floor (* 1e9 (/ seconds faster)))) 0)))

  (define (random-bytes n)
    (let ([bv (make-bytevector n)])
      (do ([i 0 (+ i 1)]) ((= i n) bv) (bytevector-u8-set! bv i (random 256)))))

  (define-record-type pipe
    (fields mutex (mutable chunks) (mutable closed?))
    (protocol (lambda (new) (lambda () (new (make-mutex) '() #f)))))

  (define (pipe-put! p v)
    (with-mutex (pipe-mutex p) (pipe-chunks-set! p (append (pipe-chunks p) (list (cons (now) v))))))

  (define (pipe-close! p) (with-mutex (pipe-mutex p) (pipe-closed?-set! p #t)))

  ;; What was put (DELAY) seconds ago, but nothing while (CUT?).
  (define (pipe-take! p delay cut?)
    (let next ()
      (or (with-mutex (pipe-mutex p)
            (cond
              [(and (pair? (pipe-chunks p)) (not (cut?)) (>= (now) (+ (delay) (caar (pipe-chunks p)))))
               (let ([v (cdar (pipe-chunks p))])
                 (pipe-chunks-set! p (cdr (pipe-chunks p)))
                 v)]
              [(and (null? (pipe-chunks p)) (pipe-closed? p)) (eof-object)]
              [else #f]))
          (begin (pause .05) (next)))))

  (define (install-in-memory! libraries imports) (for-each (lambda (form) (eval form (interaction-environment))) libraries))

  ;; Returns a procedure that tells whether one of the kinds it is given
  ;; troubles the line now, at some random times of SECONDS from START on.
  (define (random-troubles start seconds)
    (let ([troubles
           (let loop ([at 8.0] [found '()])
             (if (> at seconds)
                 found
                 (let ([to (+ at (random 30.0))])
                   (loop (+ to 4.0 (random 15.0))
                     (cons (vector (vector-ref '#(up down both slow box-sleeps tuna-sleeps) (random 6)) at to) found)))))])
      (lambda kinds
        (let ([t (- (now) start)])
          (exists (lambda (x) (and (memq (vector-ref x 0) kinds) (<= (vector-ref x 1) t (vector-ref x 2)))) troubles)))))

  (define-record-type (line %make-line line?) (fields up down))

  (define (line-put! l bytes) (pipe-put! (line-up l) bytes))

  ;; As the connection ends when its server does.
  (define (line-end! l) (pipe-close! (line-down l)))

  ;; A line that TROUBLED? tells of, whose far end is what SERVER returns
  ;; once the login has come about. HEAR is called with the line and
  ;; connected, then with the line and what comes, until the end of file.
  (define (make-line troubled? server hear)
    (define (delay) (if (troubled? 'slow) 3.5 .1))
    (let ([l (%make-line (make-pipe) (make-pipe))])
      (fork-thread
        (lambda ()
          (pipe-put! (line-down l) 'login)
          (pipe-take! (line-down l) (lambda () (* 8 (delay))) (lambda () (troubled? 'up 'down 'both 'box-sleeps 'tuna-sleeps)))
          (let ([s (server)])
            (fork-thread
              (lambda ()
                (serve-connection! s
                  (lambda () (pipe-take! (line-up l) delay (lambda () (troubled? 'up 'both 'box-sleeps 'tuna-sleeps))))
                  (lambda (bytes) (pipe-put! (line-down l) bytes))
                  (lambda () (pipe-close! (line-down l)) (pipe-close! (line-up l)))))))
          (hear l 'connected)
          (let loop ()
            (let ([v (pipe-take! (line-down l) delay (lambda () (troubled? 'down 'both 'tuna-sleeps)))])
              (hear l v)
              (unless (eof-object? v) (loop))))))
      l))

  ;; Returns a procedure that tells how long, in a test's seconds, this
  ;; computer has let a thread wait that wanted to run.
  (define (longest-stall)
    (let ([longest 0])
      (fork-thread
        (lambda ()
          (let loop ([before (now)])
            (sleep (make-time 'time-duration 1000000 0))
            (let ([after (now)])
              (set! longest (max longest (- after before)))
              (loop after)))))
      (lambda () longest))))
