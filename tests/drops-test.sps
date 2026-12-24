(import (chezscheme) (test) (line) (remote-server calling) (remote-server serving))

;; Each job is echoed with its number once, and counts its starts.
(define worker '(lambda (name input emit) (emit (cons name input))))

(define (run schedule-seconds deaths?)
  (define m (make-mutex))
  (define c (make-caller))
  (define cuts (map (lambda (i) (cons (* (+ i 1) 20.0) (random 18.0))) (iota (- (quotient schedule-seconds 20) 1))))
  ;; By the clock, since a computer slow to wake a thread takes few turns
  ;; of the loop below.
  (define deaths (if deaths? (list-sort < (list (random (inexact schedule-seconds)) (random (inexact schedule-seconds)))) '()))
  (define start (now))
  (define one-way (random 3))
  (define (cut? way)
    (lambda ()
      (let ([t (- (now) start)])
        (and (or (= one-way 2) (= one-way way))
             (exists (lambda (cut) (<= (car cut) t (+ (car cut) (cdr cut)))) cuts)))))
  (define server (make-server void now install-in-memory!))
  (define line #f)                      ; the caller's connection: (up . down)
  (define asked '()) (define answered '()) (define dials 0) (define events '()) (define up? #f)
  (define serving #f)                   ; the server that LINE leads to
  (define welcomed-by #f)
  (define replaced 0) (define told 0) (define failed 0)
  (define (act! actions)
    (for-each
      (lambda (a)
        (case (car a)
          [(dial) (set! dials (+ dials 1)) (dial!)]
          [(close) (set! line #f)]
          [(write) (when line (pipe-put! (car line) (cdr a)))]
          [(message)
           (let ([d (cdr a)])
             (case (vector-ref d 0)
               [(result) (set! answered (cons (cons (vector-ref d 1) (vector-ref d 2)) answered))]
               [(end) (set! events (cons (vector-ref d 1) events))]))]
          [(new-server failed)
           (if (eq? (car a) 'failed) (set! failed (+ failed 1)) (set! told (+ told 1)))
           (set! asked (filter (lambda (j) (memv (car j) events)) asked))]
          [(up)
           (set! up? #t)
           (when (and welcomed-by (not (eq? welcomed-by serving))) (set! replaced (+ replaced 1)))
           (set! welcomed-by serving)]
          [(waiting) (set! up? #f)]))
      actions))
  (define (dial!)
    (let ([mine (cons (make-pipe) (make-pipe))])
      (set! line mine)
      (fork-thread
        (lambda ()
          ;; A login is itself a few trips.
          (pipe-put! (cdr mine) 'login)
          (let ([ready (pipe-take! (cdr mine) (lambda () .8) (cut? 0))])
            (let ([s server])
              (with-mutex m (when (eq? line mine) (set! serving s)))
              (fork-thread
                (lambda ()
                  (serve-connection! s (lambda () (pipe-take! (car mine) (lambda () .1) (cut? 1))) (lambda (bv) (pipe-put! (cdr mine) bv))
                    (lambda () (pipe-close! (cdr mine)) (pipe-close! (car mine)))))))
            (with-mutex m (when (eq? line mine) (act! (caller-connected! c (now)))))
            (let loop ()
              (let ([v (pipe-take! (cdr mine) (lambda () .1) (cut? 0))])
                (with-mutex m
                  (when (eq? line mine)
                    (if (eof-object? v)
                        (begin (set! line #f) (act! (caller-lost! c (now) #f)))
                        (act! (caller-heard! c (now) v)))))
                (unless (eof-object? v) (loop)))))))))
  (let loop ([n 0] [next (+ start 1)])
    (define ask? (and (>= (now) next) (< (- (now) start) schedule-seconds)))
    (with-mutex m
      (act! (caller-tick! c (now)))
      (when ask?
        (let ([input (random-bytes (if (= 0 (random 5)) 200000 (random 200)))])
          (set! asked (cons (list n n input) asked))
          (act! (caller-say! c (now) (vector 'start n '() '() worker n input) #f)))))
    (when (and (pair? deaths) (>= (- (now) start) (car deaths)))
      (set! deaths (cdr deaths))
      ;; The connection ends as its server does.
      (with-mutex m
        (set! server (make-server void now install-in-memory!))
        (when line (pipe-close! (cdr line)))))
    (pause .1)
    (let ([idle? (with-mutex m (and (> (- (now) start) schedule-seconds) (not (caller-wait c (now)))))])
      (cond
        [idle? (void)]
        [(> (- (now) start) (+ schedule-seconds 200))
         (error 'run "still waiting" (caller-wait c (now)) up? (length asked) (length events))]
        [ask? (loop (+ n 1) (+ (now) (random 6.0)))]
        [else (loop n next)])))
  (with-mutex m
    (list dials failed replaced told
      ;; Every job asked and not lost with its server has ended once, with one answer, its own.
      (for-all
        (lambda (j)
          (and (= 1 (length (filter (lambda (n) (= n (car j))) events)))
               (let ([mine (filter (lambda (a) (= (car a) (car j))) answered)])
                 (and (= 1 (length mine)) (equal? (cons (cadr j) (caddr j)) (cdar mine))))))
        asked)
      (= (length events) (length (list-sort < (let unique ([l events]) (cond [(null? l) '()] [(memv (car l) (cdr l)) (unique (cdr l))] [else (cons (car l) (unique (cdr l)))]))))))))

(test "through cuts of one way or both, every job is answered once, in full"
  (let loop ([i 0] [dials 0])
    (if (= i 12)
        (check-equal? #t (> dials 24))
        (let ([r (run 100 #f)])
          (check-equal? '(0 0 0 #t #t) (cdr r))
          (loop (+ i 1) (+ dials (car r)))))))

(test "when the server itself ends now and then, the caller is told, and every job of the servers that lived is answered once"
  (let loop ([i 0] [all-replaced 0])
    (if (= i 12)
        (check-equal? #t (> all-replaced 5))
        (let-values ([(replaced told . answered) (apply values (cddr (run 100 #t)))])
          (check-equal? replaced told)
          (check-equal? '(#t #t) answered)
          (loop (+ i 1) (+ all-replaced replaced))))))
