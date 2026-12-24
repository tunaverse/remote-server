(import (chezscheme) (test) (line) (remote-server calling) (remote-server serving))

;; Commands, which must not come late, and reads, which may, through cuts of
;; one way or both, a slow line, sleep of either end and dying servers. SEED
;; and RUNS try others and more.
(define seed (string->number (or (getenv "SEED") "1")))
(define runs (string->number (or (getenv "RUNS") "6")))
(define schedule-seconds 120)

(random-seed seed)

(define stall (longest-stall))

(define ran-mutex (make-mutex))
(define ran '())
(putprop 'late-test 'ran! (lambda (n) (with-mutex ran-mutex (set! ran (cons (cons n (now)) ran)))))
(define worker '(lambda (name input emit) ((getprop 'late-test 'ran! #f) name) (emit name)))

(define-record-type asked (fields number command? at))
(define-record-type trouble (fields kind from to))

(define (random-troubles)
  (let loop ([at 8.0] [found '()])
    (if (> at schedule-seconds)
        found
        (let ([to (+ at (random 30.0))])
          (loop (+ to 4.0 (random 15.0))
            (cons (make-trouble (vector-ref '#(up down both slow box-sleeps tuna-sleeps) (random 6)) at to) found))))))

;; Returns what went wrong, the longest time from asking a command to its
;; run, and how many commands ended, were not done and are not known.
(define (run deaths?)
  (define m (make-mutex))
  (define c (make-caller))
  ;; By the clock, since a computer slow to wake a thread takes few turns
  ;; of the loop below.
  (define deaths (if deaths? (list-sort < (list (random (inexact schedule-seconds)) (random (inexact schedule-seconds)))) '()))
  (define start (now))
  (define troubles (random-troubles))
  (define (troubled? . kinds)
    (let ([t (- (now) start)])
      (exists (lambda (x) (and (memq (trouble-kind x) kinds) (<= (trouble-from x) t (trouble-to x)))) troubles)))
  (define (delay) (if (troubled? 'slow) 3.5 .1))
  ;; The server's clock has its own beginning.
  (define skew (- (random 100000.0) 50000.0))
  (define (box-clock) (+ (now) skew))
  (define (new-server) (make-server void box-clock install-in-memory!))
  (define server (new-server))
  (define line #f)                      ; the caller's connection: (up . down)
  (define told (make-eqv-hashtable))
  (define all '())
  (define (tell! n how) (hashtable-update! told n (lambda (told) (cons (cons how (now)) told)) '()))
  (define (act! actions)
    (for-each
      (lambda (a)
        (case (car a)
          [(dial) (dial!)]
          [(close) (set! line #f)]
          [(write) (when line (pipe-put! (car line) (cdr a)))]
          [(message) (when (eq? (vector-ref (cdr a) 0) 'end) (tell! (vector-ref (cdr a) 1) (if (eq? 'not-done (vector-ref (cdr a) 2)) 'not-done 'ended)))]
          [(late) (tell! (vector-ref (cdr a) 1) 'not-done)]
          [(new-server failed)
           (for-each
             (lambda (x)
               (let ([n (asked-number x)])
                 (unless (hashtable-contains? told n) (tell! n (if (memv n (cdr a)) 'not-done 'unknown)))))
             all)]))
      actions))
  (define (dial!)
    (let ([mine (cons (make-pipe) (make-pipe))])
      (set! line mine)
      (fork-thread
        (lambda ()
          (pipe-put! (cdr mine) 'login)
          (pipe-take! (cdr mine) (lambda () (* 8 (delay))) (lambda () (troubled? 'up 'down 'both 'box-sleeps 'tuna-sleeps)))
          (let ([s server])
            (fork-thread
              (lambda ()
                (serve-connection! s
                  (lambda () (pipe-take! (car mine) delay (lambda () (troubled? 'up 'both 'box-sleeps 'tuna-sleeps))))
                  (lambda (bytes) (pipe-put! (cdr mine) bytes))
                  (lambda () (pipe-close! (cdr mine)) (pipe-close! (car mine)))))))
          (with-mutex m (when (eq? line mine) (act! (caller-connected! c (now)))))
          (let loop ()
            (let ([v (pipe-take! (cdr mine) delay (lambda () (troubled? 'down 'both 'tuna-sleeps)))])
              (with-mutex m
                (when (eq? line mine)
                  (if (eof-object? v)
                      (begin (set! line #f) (act! (caller-lost! c (now) #f)))
                      (act! (caller-heard! c (now) v)))))
              (unless (eof-object? v) (loop))))))))
  (with-mutex ran-mutex (set! ran '()))
  (let loop ([n 1] [next (+ start 1)])
    (cond
      [(troubled? 'tuna-sleeps) (pause .2) (loop n next)]
      [else
       (let ([ask? (and (>= (now) next) (< (- (now) start) schedule-seconds))])
         (with-mutex m
           (act! (caller-tick! c (now)))
           (when ask?
             (let ([command? (< (random 10) 7)] [at (now)])
               (set! all (cons (make-asked n command? at) all))
               (act! (caller-say! c at (vector 'start n '() '() worker n (random-bytes (if (= 0 (random 6)) 60000 (random 200))))
                       (and command? at))))))
         (when (and (pair? deaths) (>= (- (now) start) (car deaths)))
           (set! deaths (cdr deaths))
           (with-mutex m
             (set! server (new-server))
             (when line (pipe-close! (cdr line)))))
         (pause .1)
         (cond
           [(with-mutex m (and (> (- (now) start) schedule-seconds) (not (caller-wait c (now))))) (void)]
           [(> (- (now) start) (+ schedule-seconds 200)) (error 'run "still waiting")]
           [ask? (loop (+ n 1) (+ (now) (random 4.0)))]
           [else (loop n next)]))]))
  (pause 2)
  (with-mutex m
    (let* ([commands (filter asked-command? all)])
      (define (times x) (map cdr (filter (lambda (r) (= (car r) (asked-number x))) ran)))
      (define (answers x) (hashtable-ref told (asked-number x) '()))
      (define (outcome x) (let ([a (answers x)]) (and (pair? a) (null? (cdr a)) (caar a))))
      (define (faulty what wrong? among) (map (lambda (x) (list what (asked-number x) (outcome x))) (filter wrong? among)))
      (define (count how) (length (filter (lambda (x) (eq? how (outcome x))) commands)))
      (list
        (append
          (faulty 'not-one-answer (lambda (x) (not (outcome x))) all)
          (faulty 'ran-twice (lambda (x) (> (length (times x)) 1)) all)
          (faulty 'wrongly-told
            (lambda (x) (case (outcome x) [(ended) (null? (times x))] [(not-done) (pair? (times x))] [else #f])) all)
          (faulty 'ran-without-the-one-before
            (lambda (x)
              (and (pair? (times x))
                   (exists (lambda (y) (and (eq? 'not-done (outcome y)) (< (asked-at y) (asked-at x) (cdar (answers y))))) commands)))
            commands))
        (apply max 0 (map (lambda (x) (- (car (times x)) (asked-at x))) (filter (lambda (x) (pair? (times x))) commands)))
        (count 'ended) (count 'not-done) (count 'unknown)))))

(test "through cuts, sleep and dying servers no command runs later than 10 seconds after it was asked, and none is told wrongly"
  (let loop ([i 0] [totals '(0 0 0)] [latest 0])
    (cond
      [(= i runs)
       ;; A thread that this computer holds up between the look at the
       ;; clock and the run may be late by that.
       (let ([allowed (+ 10 (stall))])
         (printf "seed ~a, ~a schedules: commands done ~a, not done ~a, not known ~a; the latest after ~,2f s of ~,2f allowed\n"
           seed runs (car totals) (cadr totals) (caddr totals) latest allowed)
         (check (<= latest allowed)))]
      [else
       (let ([r (run (odd? i))])
         (check-equal? '() (car r))
         (loop (+ i 1) (map + totals (cddr r)) (max latest (cadr r))))])))
