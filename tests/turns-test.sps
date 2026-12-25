(import (chezscheme) (test) (remote-server link) (only (cbor) cbor->datum))

(define (parts-of o)
  (let loop ([found '()])
    (let ([f (outgoing-next! o 0 values)])
      (if f
          (loop (cons (car ((make-frame-reader) f)) found))
          (reverse found)))))
(define (lanes parts) (map (lambda (p) (vector-ref p 2)) parts))
(define (numbers parts) (map (lambda (p) (vector-ref p 1)) parts))
(define (message lane size) (vector 'send lane (make-bytevector size 7)))

(test "messages take turns by the part, a job that said nothing first, those of one job stay in order, and one that must not come late goes before all"
  (let ([o (make-outgoing)])
    (outgoing-add! o (message 1 40000) #f #f)
    (outgoing-add! o (message 2 20000) #f #f)
    (outgoing-add! o (message 1 10) #f #f)
    (outgoing-add! o (message 3 10) 5 #f)
    (let ([parts (parts-of o)])
      (check-equal? '(in-time 2 1 2 1 1 1) (lanes parts))
      (check-equal? '(1 2 3 4 5 6 7) (numbers parts))
      (check-equal? '(5 #f #f #f #f #f #f) (map (lambda (p) (vector-ref p 5)) parts)))))

(test "at first no more than 64 KB waits for an answer, but what must not come late goes all the same"
  (let ([o (make-outgoing)])
    (outgoing-add! o (message 1 1000000) #f #f)
    (check-equal? '(1 2 3 4) (numbers (parts-of o)))
    (check-equal? '() (parts-of o))
    (outgoing-add! o (message 2 10) 5 #f)
    (check-equal? '(in-time) (lanes (parts-of o)))))

(define (after-again o received) (outgoing-again! o received #t) (parts-of o))

(test "on a new connection what the other end has not goes again, what must not come late first and no more than at first, and each part comes once"
  (let ([o (make-outgoing)] [i (make-incoming)])
    (define (take! part) (apply incoming-take! i (list-head (cdr (vector->list part)) 4)))
    (outgoing-add! o (message 1 100000) #f #f)
    (outgoing-add! o (message 2 30000) #f #f)
    (outgoing-add! o (message 3 10) 5 #f)
    (let ([parts (parts-of o)])
      (check-equal? '(in-time 2 1 2 1 1) (lanes parts))
      (for-each take! (list-head parts 2)))
    (outgoing-add! o (message 4 10) 5 #f)
    (let ([parts (after-again o 2)])
      (check-equal? '((in-time 2 1 1 1 1) (3 4 5 6 7 8)) (list (lanes parts) (numbers parts)))
      (let loop ([parts parts] [whole '()])
        (cond
          [(pair? parts) (loop (cdr parts) (append whole (filter values (list (take! (car parts))))))]
          [(outgoing-empty? o) (check-equal? (list (message 4 10) (message 2 30000) (message 1 100000)) (map cbor->datum whole))]
          [else
           (outgoing-received! o (incoming-count i) #f)
           (loop (parts-of o) whole)])))))

(test "a message taken back leaves nothing behind that the other end had of it"
  (let ([o (make-outgoing)] [i (make-incoming)])
    (define (take! part)
      (case (vector-ref part 0)
        [(part) (let ([bytes (apply incoming-take! i (list-head (cdr (vector->list part)) 4))]) (and bytes (vector-ref (cbor->datum bytes) 1)))]
        [else (incoming-skip! i (vector-ref part 1) (vector-ref part 2)) 'skipped]))
    (outgoing-add! o (message 1 40000) 0 #f)
    (outgoing-add! o (message 2 10) 0 #f)
    (check-equal? '(#f) (map take! (list-head (parts-of o) 1)))
    (outgoing-again! o 1 #t)
    (outgoing-drop! o (outgoing-in-time o))
    (check-equal? '() (outgoing-in-time o))
    (outgoing-add! o (message 3 10) 1 #f)
    (check-equal? '(skipped 3) (map take! (parts-of o)))
    ;; Those that have a number are taken back before it is known whether
    ;; they came.
    (outgoing-add! o (message 4 20000) 2 #f)
    (map take! (list-head (parts-of o) 1))
    (outgoing-drop! o (outgoing-in-time o))
    (outgoing-add! o (message 5 10) 3 #f)
    (check-equal? '(skipped 5) (map take! (after-again o (incoming-count i))))
    (outgoing-received! o (incoming-count i) #f)
    (check-equal? #t (outgoing-empty? o))))

(test "keys that never stop hold up nothing else"
  (let ([o (make-outgoing)])
    (define (lanes-at now)
      (let loop ([found '()])
        (let ([f (outgoing-next! o now values)])
          (if f (loop (cons (vector-ref (car ((make-frame-reader) f)) 2) found)) found))))
    (outgoing-add! o (message 2 1) 0 #f)
    (lanes-at 0)
    (outgoing-received! o 1 .02)
    ;; A key each .1 s, each answered after .3 s.
    (let loop ([i 0] [seen '()])
      (if (= i 100)
          (check (and (memv 1 seen) #t))
          (let ([now (+ 11 (* i .1))])
            (when (>= i 3) (outgoing-received! o (- i 1) now))
            (outgoing-add! o (message 2 1) now #f)
            (when (= i 5) (outgoing-add! o (message 1 10) #f #f))
            (loop (+ i 1) (append (lanes-at now) seen)))))))

(test "a connection made again with many small answers unread takes them back at once"
  (let ([o (make-outgoing)])
    (outgoing-add! o (message 1 10) #f #f)
    (outgoing-again! o 0 #f)
    (do ([i 0 (+ i 1)]) ((= i 110000)) (outgoing-add! o (message 1 100) #f #f))
    (let ([sent (length (parts-of o))] [began (current-time 'time-thread)])
      (outgoing-again! o 0 #f)
      (let ([took (time-difference (current-time 'time-thread) began)])
        (check (> sent 1000))
        (check (< (+ (time-second took) (/ (time-nanosecond took) 1e9)) .5)))
      (check-equal? (iota sent) (map (lambda (p) (- (vector-ref p 1) 1)) (parts-of o))))))
