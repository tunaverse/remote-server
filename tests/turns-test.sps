(import (chezscheme) (test) (remote-server link) (only (cbor) cbor->datum))

(define (parts-of o)
  (let loop ([found '()])
    (let ([f (outgoing-next! o values)])
      (if f
          (loop (cons (car ((make-frame-reader) f)) found))
          (reverse found)))))
(define (lanes parts) (map (lambda (p) (vector-ref p 2)) parts))
(define (numbers parts) (map (lambda (p) (vector-ref p 1)) parts))
(define (message lane size) (vector 'send lane (make-bytevector size 7)))

(test "messages take turns by the part, those of one job stay in order, and one that must not come late goes before all"
  (let ([o (make-outgoing)])
    (outgoing-add! o (message 1 40000) #f)
    (outgoing-add! o (message 2 20000) #f)
    (outgoing-add! o (message 1 10) #f)
    (outgoing-add! o (message 3 10) 5)
    (let ([parts (parts-of o)])
      (check-equal? '(in-time 1 2 1 2 1 1) (lanes parts))
      (check-equal? '(1 2 3 4 5 6 7) (numbers parts))
      (check-equal? '(5 #f #f #f #f #f #f) (map (lambda (p) (vector-ref p 5)) parts)))))

(test "no more than 256 KB waits for an answer, but what must not come late goes all the same"
  (let ([o (make-outgoing)])
    (outgoing-add! o (message 1 1000000) #f)
    (let ([sent (length (parts-of o))])
      (check-equal? 16 sent)
      (check-equal? '() (parts-of o))
      (outgoing-add! o (message 2 10) 5)
      (check-equal? '(in-time) (lanes (parts-of o)))
      (outgoing-received! o 3)
      (check-equal? '(18 19 20) (numbers (parts-of o)))
      ;; What was not received goes again, whatever the window.
      (check-equal? '(4 5 6) (list-head (numbers (map (lambda (f) (car ((make-frame-reader) f))) (outgoing-frames o values))) 3)))))

(test "a message taken back leaves its number behind, and what the other end had of it"
  (let ([o (make-outgoing)] [i (make-incoming)])
    (define (take! part)
      (case (vector-ref part 0)
        [(part) (let ([bytes (apply incoming-take! i (list-head (cdr (vector->list part)) 4))]) (and bytes (vector-ref (cbor->datum bytes) 1)))]
        [else (incoming-skip! i (vector-ref part 1) (vector-ref part 2)) 'skipped]))
    (outgoing-add! o (message 1 40000) 0)
    (outgoing-add! o (message 2 10) 0)
    (let ([parts (parts-of o)])
      (check-equal? '(#f) (map take! (list-head parts 1)))
      (outgoing-received! o 1)
      (check-equal? '(1 2) (map (lambda (m) (vector-ref m 1)) (outgoing-drop! o (lambda (e) #t))))
      (outgoing-add! o (message 3 10) 1)
      (check-equal? '(skipped skipped skipped) (map (lambda (f) (take! (car ((make-frame-reader) f)))) (outgoing-frames o values)))
      (check-equal? '(3) (map take! (parts-of o))))))
