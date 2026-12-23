(import (chezscheme) (test) (remote-server calling) (remote-server serving) (remote-server link))

;; Both ends of the link in one process, over a line that is cut, delays
;; what it carries and lets an old connection's bytes come late. The
;; caller's seconds pass FASTER times as fast as the clock's.
(define faster 50)

(define (now)
  (let ([t (current-time 'time-monotonic)]) (* faster (+ (time-second t) (/ (time-nanosecond t) 1e9)))))

(define (pause seconds) (sleep (make-time 'time-duration (exact (floor (* 1e9 (/ seconds faster)))) 0)))

(define-record-type pipe (fields mutex changed (mutable chunks) (mutable closed?))
  (protocol (lambda (new) (lambda () (new (make-mutex) (make-condition) '() #f)))))

(define (pipe-put! p v)
  (with-mutex (pipe-mutex p)
    (pipe-chunks-set! p (append (pipe-chunks p) (list (cons (now) v))))
    (condition-broadcast (pipe-changed p))))

(define (pipe-close! p) (with-mutex (pipe-mutex p) (pipe-closed?-set! p #t) (condition-broadcast (pipe-changed p))))

;; What was put DELAY seconds ago, but nothing while the line is cut.
(define (pipe-take! p delay cut?)
  (let next ()
    (let ([v (with-mutex (pipe-mutex p)
               (cond
                 [(and (pair? (pipe-chunks p)) (not (cut?)) (>= (now) (+ delay (caar (pipe-chunks p)))))
                  (let ([v (cdar (pipe-chunks p))]) (pipe-chunks-set! p (cdr (pipe-chunks p))) v)]
                 [(and (null? (pipe-chunks p)) (pipe-closed? p)) (eof-object)]
                 [else #f]))])
      (or v (begin (pause .05) (next))))))

(define (random-bytes n) (let ([bv (make-bytevector n)]) (do ([i 0 (+ i 1)]) ((= i n) bv) (bytevector-u8-set! bv i (random 256)))))

;; Each job is echoed with its number once, and counts its starts.
(define worker '(lambda (name input emit) (emit (cons name input))))

(define (run schedule-seconds deaths?)
  (define m (make-mutex))
  (define c (make-caller))
  (define cuts (map (lambda (i) (cons (* (+ i 1) 20.0) (random 18.0))) (iota (- (quotient schedule-seconds 20) 1))))
  (define start (now))
  (define one-way (random 3))
  (define (cut? way)
    (lambda ()
      (let ([t (- (now) start)])
        (and (or (= one-way 2) (= one-way way))
             (exists (lambda (cut) (<= (car cut) t (+ (car cut) (cdr cut)))) cuts)))))
  (define server (make-server void))
  (define line #f)                      ; the caller's connection: (up . down)
  (define asked '()) (define answered '()) (define dead 0) (define dials 0) (define events '()) (define up? #f)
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
           (set! dead (+ dead 1))
           (set! asked (filter (lambda (j) (memv (car j) events)) asked))]
          [(up) (set! up? #t)]
          [(waiting) (set! up? #f)]))
      actions))
  (define (dial!)
    (let ([mine (cons (make-pipe) (make-pipe))])
      (set! line mine)
      (fork-thread
        (lambda ()
          ;; A login is itself a few trips.
          (pipe-put! (cdr mine) 'login)
          (let ([ready (pipe-take! (cdr mine) .8 (cut? 0))])
            (let ([s server])
              (fork-thread
                (lambda ()
                  (serve-connection! s (lambda () (pipe-take! (car mine) .1 (cut? 1))) (lambda (bv) (pipe-put! (cdr mine) bv))
                    (lambda () (pipe-close! (cdr mine)) (pipe-close! (car mine)))))))
            (with-mutex m (when (eq? line mine) (act! (caller-connected! c (now)))))
            (let loop ()
              (let ([v (pipe-take! (cdr mine) .1 (cut? 0))])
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
          (act! (caller-say! c (now) (vector 'start n '() '() worker n input))))))
    (when (and deaths? (= 0 (random 400)))
      ;; The connection ends as its server does.
      (with-mutex m
        (set! server (make-server void))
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
    (list dials dead
      (length asked)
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
          (check-equal? '(0 #t #t) (list (cadr r) (cadddr r) (list-ref r 4)))
          (loop (+ i 1) (+ dials (car r)))))))

(test "when the server itself ends now and then, the caller is told, and every job of the servers that lived is answered once"
  (let loop ([i 0] [dead 0])
    (if (= i 12)
        (check-equal? #t (> dead 5))
        (let ([r (run 100 #t)])
          (check-equal? '(#t #t) (list (cadddr r) (list-ref r 4)))
          (loop (+ i 1) (+ dead (cadr r)))))))
