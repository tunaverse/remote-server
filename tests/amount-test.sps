(import (chezscheme) (test) (remote-server link))

;; Both ends' parts of a line in one process, on a clock of the test's own.
;; Each way carries what it is given in order, at a rate and with a delay
;; that may change with the time, so what waits is a queue as in a router.

(define-record-type way (fields rate delay lose (mutable free) (mutable items) (mutable last)))

;; RATE and DELAY are procedures of the time.
(define (new-way rate delay lose) (make-way rate delay lose 0 '() 0))

;; A lost packet holds up all behind it until it was sent again.
(define (way-put! w now size v)
  (let* ([start (max now (way-free w))] [end (+ start (/ size ((way-rate w) start)))]
         [lost? (exists (lambda (i) (< (random 1.0) (way-lose w))) (iota (+ 1 (quotient size 1448))))]
         [delay ((way-delay w) start)]
         [at (max (way-last w) (+ end delay (if lost? (+ .01 (* 2 delay)) 0)))])
    (way-free-set! w end)
    (way-last-set! w at)
    (way-items-set! w (append (way-items w) (list (cons at v))))))

(define-record-type side (fields out incoming answers way read heard))

(define older? (make-parameter #f))

(define (new-side way heard)
  (let ([o (make-outgoing)])
    (outgoing-again! o 0 (not (older?)))
    (make-side o (make-incoming) (make-answers) way (make-frame-reader) heard)))

;; An older end answers only what completes a message, and else each 64 KB.
(define (answer-at s)
  (let ([due (answers-due (side-answers s))]) (if (and (older?) (not (eqv? due -inf.0))) #f due)))

(define (side-pump! s now)
  (define (put! f) (way-put! (side-way s) now (bytevector-length f) f))
  (let ([due (answer-at s)])
    (when (and due (>= now due))
      (answers-given! (side-answers s) now)
      (put! (frame (vector 'received (incoming-count (side-incoming s)))))))
  (let loop ()
    (let ([f (outgoing-next! (side-out s) now values)])
      (when f (put! f) (loop)))))

(define (side-hear! s now bytes)
  (for-each
    (lambda (d)
      (case (vector-ref d 0)
        [(received) (outgoing-received! (side-out s) (vector-ref d 1) now)]
        [(part)
         (answers-part! (side-answers s) (vector-ref d 4))
         (let ([whole (incoming-take! (side-incoming s) (vector-ref d 1) (vector-ref d 2) (vector-ref d 3) (vector-ref d 4))])
           (when whole
             (when (older?) (answers-at-once! (side-answers s)))
             ((side-heard s) now whole)))]))
    ((side-read s) bytes)))

(define (next-of s)
  (let ([items (way-items (side-way s))]) (if (null? items) +inf.0 (caar items))))

(define (message job size) (vector 'send job (make-bytevector size 7)))
(define key-job 1)
(define-record-type key (fields typed took))

;; Transfers, each a pair of its start and its size, and beside them keys,
;; each typed .05 s after the echo of the one before. RATE and TRIP, that
;; of a byte there and back, are procedures of the time, and LOSE is the
;; share of packets lost. Returns when each transfer had arrived and the keys.
(define (transfer rate trip lose transfers down?)
  (define (delay now) (/ (trip now) 2))
  (define up (new-way rate delay lose))
  (define down (new-way rate delay lose))
  (define keys '()) (define typed #f) (define next-key 0)
  (define left transfers) (define ends '()) (define last-job key-job) (define running 0)
  (define (arrive! now size)
    (set! running (- running 1))
    (set! ends (cons now ends)))
  (define here
    (new-side up
      (lambda (now whole)
        (if (< (bytevector-length whole) 100)
            (begin (set! keys (cons (make-key typed (- now typed)) keys)) (set! typed #f) (set! next-key (+ now .05)))
            (arrive! now whole)))))
  (define there
    (new-side down
      (lambda (now whole)
        (if (< (bytevector-length whole) 100)
            (outgoing-add! (side-out there) (message key-job 1) #f #f)
            (arrive! now whole)))))
  (random-seed 1)
  (let loop ([now 0])
    (let start! ()
      (when (and (pair? left) (<= (caar left) now))
        (set! last-job (+ last-job 1))
        (set! running (+ running 1))
        (outgoing-add! (side-out (if down? there here)) (message last-job (cdar left)) #f #f)
        (set! left (cdr left))
        (start!)))
    (when (and (> running 0) (not typed) (>= now next-key))
      (set! typed now)
      (outgoing-add! (side-out here) (message key-job 1) now #f))
    (side-pump! here now)
    (side-pump! there now)
    (if (and (null? left) (= running 0) (not typed))
        (values (reverse ends) (reverse keys))
        (let ([t (max now
                   (min (next-of here) (next-of there)
                     (if (or typed (= running 0)) +inf.0 next-key)
                     (if (null? left) +inf.0 (caar left))
                     (or (answer-at here) +inf.0) (or (answer-at there) +inf.0)))])
          (define (hear-from! s other)
            (let ([items (way-items (side-way s))])
              (when (and (pair? items) (<= (caar items) t))
                (way-items-set! (side-way s) (cdr items))
                (side-hear! other t (cdar items))
                (hear-from! s other))))
          (when (= t +inf.0) (error 'transfer "each end waits for the other" now))
          (hear-from! here there)
          (hear-from! there here)
          (loop t)))))

(define (steady v) (lambda (t) v))
(define (times keys) (list-sort < (map key-took keys)))
(define (median keys) (list-ref (times keys) (quotient (length keys) 2)))
(define (worst keys) (apply max (times keys)))
(define (from t keys) (filter (lambda (k) (>= (key-typed k) t)) keys))

(define-syntax with-transfer
  (syntax-rules () [(_ (ends keys) e body ...) (let-values ([(ends keys) e]) body ...)]))

;; NAME of the line, its bytes a second, trip and loss, how large the
;; transfer is, how much longer than the line alone it may take, and the
;; median and the worst time of a key.
(define-syntax rows
  (syntax-rules ()
    [(_ (name rate trip lose size longer median-limit worst-limit) ...)
     (begin
       (test (format "a key beside a transfer on a line of ~a" name)
         (for-each
           (lambda (down?)
             (with-transfer (ends keys) (transfer (steady rate) (steady trip) lose (list (cons 0 size)) down?)
               (printf "~a, ~a: ~,2f s where the line needs ~,2f; a key ~,0f ms, the worst ~,0f\n" name (if down? "from there" "to there")
                 (car ends) (/ size rate) (* 1000 (median keys)) (* 1000 (worst keys)))
               (check (<= (car ends) (* longer (/ size rate))))
               (check (<= (median keys) median-limit))
               (check (<= (worst keys) worst-limit))))
           '(#f #t)))
       ...)]))
(rows
  ("200 KB/s and 80 ms" 200e3 .08 0 3000000 1.05 .37 .48)
  ("5 Mbit/s and 100 ms" 625e3 .1 0 6000000 1.05 .28 .4)
  ("20 Mbit/s and 100 ms" 2.5e6 .1 0 10000000 1.1 .25 .35)
  ("50 Mbit/s and 100 ms that loses packets" 6.25e6 .1 .01 4000000 4 .3 .45)
  ;; At most 1 MB a trip, so 2 s and what it takes to come to that.
  ("1 Gbit/s and 200 ms" 125e6 .2 0 10000000 42 .36 .4))

(define (after t before then) (lambda (now) (if (< now t) before then)))

(test "a line that becomes slow in the middle of a transfer makes keys wait only for what was on its way, and one that becomes fast is used at once"
  (for-each
    (lambda (down?)
      (with-transfer (ends keys) (transfer (after 3 2.5e6 200e3) (steady .1) 0 '((0 . 10500000)) down?)
        (check (<= (worst (from 5 keys)) .6))
        (check (<= (median (from 5 keys)) .5))
        (check (<= (car ends) 21)))
      (with-transfer (ends keys) (transfer (after 3 200e3 2.5e6) (steady .1) 0 '((0 . 10000000)) down?)
        (check (<= (car ends) 7.5))))
    '(#f #t)))

(test "a line whose trip becomes longer is used as well as before within 10 seconds"
  (for-each
    (lambda (down?)
      (with-transfer (ends keys) (transfer (steady 2.5e6) (after 3 .02 .3) 0 '((0 . 50000000)) down?)
        (check (<= (car ends) 32))
        (check (<= (median (from 15 keys)) .5))))
    '(#f #t)))

(test "beside two transfers a key waits no longer than beside one"
  (for-each
    (lambda (down?)
      (with-transfer (ends keys) (transfer (steady 200e3) (steady .08) 0 '((0 . 1500000) (0 . 1500000)) down?)
        (check (<= (median keys) .37))
        (check (<= (apply max ends) 15.8))
        (check (<= (- (apply max ends) (apply min ends)) .3))))
    '(#f #t)))

(test "after a minute with nothing to carry, a line that was fast and is slow makes no key wait for more than 64 KB, and one that is as fast is used as well as at first"
  (for-each
    (lambda (down?)
      (with-transfer (ends keys) (transfer (after 30 125e6 200e3) (steady .2) 0 '((0 . 10000000) (70 . 1000000)) down?)
        (check (<= (worst (from 70 keys)) .8)))
      (with-transfer (ends keys) (transfer (steady 125e6) (steady .2) 0 '((0 . 10000000) (70 . 10000000)) down?)
        (check (<= (- (cadr ends) 70) (+ .5 (car ends))))))
    '(#f #t)))

(test "an end that answers only each 64 KB and at the end of a message is never waited for"
  (parameterize ([older? #t])
    (for-each
      (lambda (rate)
        (with-transfer (ends keys) (transfer (steady rate) (steady .08) 0 '((0 . 3000000) (40 . 3000000)) #f)
          (check (<= (car ends) (+ .5 (* 1.05 (/ 3000000 rate)))))
          (check (<= (- (cadr ends) 40) (+ .5 (* 1.05 (/ 3000000 rate)))))))
      '(200e3 2.5e6))))

(test "the end of what came close together is answered too, and one part after the other no more than each 20 ms"
  (let ([a (make-answers)])
    (check-equal? #f (answers-due a))
    (answers-part! a (make-bytevector 16384))
    (check (<= (answers-due a) 0))
    (answers-given! a 5)
    (answers-part! a (make-bytevector 16384))
    (check-equal? 5.02 (answers-due a))
    (for-each (lambda (i) (answers-part! a (make-bytevector 16384))) (iota 3))
    (check (<= (answers-due a) 5))))
