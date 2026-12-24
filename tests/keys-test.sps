(import (chezscheme) (test) (line) (remote-server calling) (remote-server serving))

;; What the user types in two terminals, and what they answer a program by
;; themselves, through the troubles of late-test, with commands and large
;; files beside them. SEED and RUNS try others and more.
(define seed (string->number (or (getenv "SEED") "1")))
(define runs (string->number (or (getenv "RUNS") "6")))
(define schedule-seconds 120)

(random-seed seed)

(define stall (longest-stall))

(define ran-mutex (make-mutex))
(define ran '())
(putprop 'keys-test 'ran! (lambda (n bytes) (with-mutex ran-mutex (set! ran (cons (list n (now) bytes) ran)))))
(define terminal '(lambda (name input emit receive) (emit 'joined) (let loop () (let ([v (receive)]) ((getprop 'keys-test 'ran! #f) (car v) (cdr v)) (loop)))))
(define reader '(lambda (name input emit receive) (receive)))

;; What went to one terminal, in its order: something typed or answered, or
;; that the user had been told of a loss and went on.
(define-record-type sent (fields number job lone? at bytes))
(define-record-type went-on (fields job))

;; KEPT is what was typed before the job had said that it is there, each a
;; procedure that sends it, or #f once it is.
(define-record-type shell (fields (mutable job) (mutable locked-at) (mutable kept)))

(define (run deaths?)
  (define m (make-mutex))
  (define c (make-caller))
  (define start (now))
  (define troubled? (random-troubles start schedule-seconds))
  (define skew (- (random 100000.0) 50000.0))
  (define (new-server) (make-server void (lambda () (+ (now) skew)) install-in-memory!))
  (define server (new-server))
  (define deaths (if deaths? (list-sort < (list (random (inexact schedule-seconds)) (random (inexact schedule-seconds)))) '()))
  (define line #f)
  (define last-job 0) (define last-number 0)
  (define all '())
  (define told (make-eqv-hashtable))
  ;; What Tuna's main thread has yet to hear, which takes it a while.
  (define unheard '())
  (define shells (list (make-shell 0 #f '()) (make-shell 0 #f '())))
  (define (act! actions)
    (for-each
      (lambda (a)
        (case (car a)
          [(dial) (set! line (make-line troubled? (lambda () server) hear!))]
          [(close) (set! line #f)]
          [(write) (when line (line-put! line (cdr a)))]
          [else
           (when (and (memq (car a) '(late unknown)) (eq? 'send (vector-ref (cdr a) 0)))
             (hashtable-update! told (car (vector-ref (cdr a) 2)) (lambda (l) (cons (car a) l)) '()))
           (set! unheard (append unheard (list (cons (+ (now) (random .8)) a))))]))
      actions))
  (define (hear! mine event)
    (with-mutex m
      (when (eq? line mine)
        (cond
          [(eq? event 'connected) (act! (caller-connected! c (now)))]
          [(eof-object? event) (set! line #f) (act! (caller-lost! c (now) #f))]
          [else (act! (caller-heard! c (now) event))]))))
  (define (new-job!) (set! last-job (+ last-job 1)) last-job)
  (define (open! s)
    (shell-job-set! s (new-job!))
    (shell-kept-set! s (or (shell-kept s) '()))
    (act! (caller-say! c (now) (vector 'start last-job '() '() terminal "/" #f) #f)))
  (define (heed-unheard!)
    (when (and (pair? unheard) (<= (caar unheard) (now)))
      (let ([a (cdar unheard)])
        (set! unheard (cdr unheard))
        (case (car a)
          [(late unknown)
           (when (eq? 'send (vector-ref (cdr a) 0))
             (for-each (lambda (s) (when (and (eqv? (shell-job s) (vector-ref (cdr a) 1)) (not (shell-locked-at s))) (shell-locked-at-set! s (now)))) shells))]
          [(message)
           (when (eq? 'result (vector-ref (cdr a) 0))
             (for-each
               (lambda (s)
                 (when (eqv? (shell-job s) (vector-ref (cdr a) 1))
                   (let ([kept (reverse (shell-kept s))])
                     (shell-kept-set! s #f)
                     (for-each (lambda (send!) (send!)) kept))))
               shells))]
          [(new-server failed)
           ;; The terminals of before are joined anew. One that lost keys
           ;; stays locked until the user goes on.
           (for-each open! shells)]
          [else (void)])
        (heed-unheard!))))
  (define (say! say s lone?)
    (let ([at (- (now) (if (= 0 (random 15)) (random 13.0) 0))] [bytes (random-bytes (if (= 0 (random 8)) 40000 1))])
      (define (send!)
        (set! last-number (+ last-number 1))
        (set! all (cons (make-sent last-number (shell-job s) lone? at bytes) all))
        (act! (say c (now) (vector 'send (shell-job s) (cons last-number bytes)) at)))
      (if (shell-kept s) (shell-kept-set! s (cons send! (shell-kept s))) (send!))))
  (define (type!)
    (let ([s (list-ref shells (random 2))])
      (cond
        [(= 0 (random 5)) (say! caller-say-or-drop! s #t)]
        [(not (shell-locked-at s)) (say! caller-say! s #f)]
        [(> (now) (+ 1 (shell-locked-at s)))
         (shell-locked-at-set! s #f)
         (set! all (cons (make-went-on (shell-job s)) all))
         (act! (caller-go-on! c (shell-job s)))])
      (case (random 12)
        [(0) (act! (caller-say! c (now) (vector 'start (new-job!) '() '() reader "/" #f) (now)))]
        [(1)
         (act! (caller-say! c (now) (vector 'start (new-job!) '() '() reader "/" #f) #f))
         (act! (caller-say! c (now) (vector 'send last-job (random-bytes 300000)) #f))]
        [else (void)])))
  (with-mutex ran-mutex (set! ran '()))
  (with-mutex m (for-each open! shells))
  (let loop ([next (+ start 1)])
    (cond
      [(troubled? 'tuna-sleeps) (pause .2) (loop next)]
      [else
       (let ([type? (and (>= (now) next) (< (- (now) start) schedule-seconds))])
         (with-mutex m
           (act! (caller-tick! c (now)))
           (heed-unheard!)
           (when type? (type!)))
         (when (and (pair? deaths) (>= (- (now) start) (car deaths)))
           (set! deaths (cdr deaths))
           (with-mutex m
             (set! server (new-server))
             (when line (line-end! line))))
         (pause .1)
         (unless (> (- (now) start) (+ schedule-seconds 60))
           (loop (if type? (+ (now) (random .8)) next))))]))
  (with-mutex m
    (let ([in-order (reverse all)] [takes (with-mutex ran-mutex ran)])
      (define (times x) (filter (lambda (r) (= (car r) (sent-number x))) takes))
      (define (told-of x) (hashtable-ref told (sent-number x) '()))
      (define (faulty what wrong? among) (map (lambda (x) (list what (sent-number x) (told-of x))) (filter wrong? among)))
      (define typed (filter (lambda (x) (and (sent? x) (not (sent-lone? x)))) in-order))
      (define answered (filter (lambda (x) (and (sent? x) (sent-lone? x))) in-order))
      ;; What ran though something typed before it had not, and the user had
      ;; not gone on between them.
      (define (after-a-loss job)
        (let loop ([l (filter (lambda (x) (eqv? job (if (sent? x) (sent-job x) (went-on-job x)))) in-order)] [lost? #f] [found '()])
          (cond
            [(null? l) (map (lambda (x) (list 'after-a-loss (sent-number x))) found)]
            [(went-on? (car l)) (loop (cdr l) #f found)]
            [(sent-lone? (car l)) (loop (cdr l) lost? found)]
            [(null? (times (car l))) (loop (cdr l) #t found)]
            [else (loop (cdr l) lost? (if lost? (cons (car l) found) found))])))
      (list
        (append
          (faulty 'twice (lambda (x) (> (length (times x)) 1)) (append typed answered))
          (faulty 'in-part (lambda (x) (exists (lambda (r) (not (bytevector=? (caddr r) (sent-bytes x)))) (times x))) (append typed answered))
          (faulty 'wrongly-told
            (lambda (x)
              (let ([told (told-of x)])
                (cond [(equal? told '()) (null? (times x))] [(equal? told '(late)) (pair? (times x))] [else (not (equal? told '(unknown)))])))
            typed)
          (faulty 'answer-told-of (lambda (x) (pair? (told-of x))) answered)
          (apply append (map after-a-loss (iota (+ 1 last-job)))))
        (apply max 0 (map (lambda (x) (- (cadar (times x)) (sent-at x))) (filter (lambda (x) (pair? (times x))) (append typed answered))))
        (length (filter (lambda (x) (pair? (times x))) typed))
        (length (filter (lambda (x) (equal? '(late) (told-of x))) typed))
        (length (filter (lambda (x) (equal? '(unknown) (told-of x))) typed))
        (length (filter (lambda (x) (null? (times x))) answered))))))

(test "through cuts, sleep and dying servers nothing typed comes later than 10 seconds or after something that was lost, a paste comes whole or never, and each loss is told once"
  (let loop ([i 0] [totals '(0 0 0 0)] [latest 0])
    (cond
      [(= i runs)
       (let ([allowed (+ 10 (stall))])
         (printf "seed ~a, ~a schedules: keys taken ~a, lost ~a, not known ~a; answers dropped ~a; the latest after ~,2f s of ~,2f allowed\n"
           seed runs (car totals) (cadr totals) (caddr totals) (cadddr totals) latest allowed)
         (check (<= latest allowed)))]
      [else
       (let ([r (run (odd? i))])
         (check-equal? '() (car r))
         (loop (+ i 1) (map + totals (cddr r)) (max latest (cadr r))))])))
