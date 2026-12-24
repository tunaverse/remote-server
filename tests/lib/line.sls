;; A line between both ends of the link in one process: pipes that delay
;; what they carry, or hold it back while the line is cut.
(library (line)
  (export faster now pause random-bytes make-pipe pipe-put! pipe-close! pipe-take! install-in-memory! longest-stall)
  (import (chezscheme))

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
