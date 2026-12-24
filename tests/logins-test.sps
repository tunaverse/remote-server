(import (chezscheme) (test) (remote-server calling) (remote-server link) (only (cbor) datum->cbor))

(define welcome (frame (vector 'welcome "a-server" 0 0)))

;; Seconds of a clock of its own, a login that takes LOGIN of them, until
;; one comes about or LIMIT has passed; how long that took, or #f.
(define (connected-after c start login limit)
  (define (dials? actions) (assq 'dial actions))
  (let loop ([now start] [dialed start])
    (cond
      [(> (- now start) limit) #f]
      [(>= now (+ dialed login))
       (caller-connected! c now)
       (caller-heard! c now welcome)
       (- now start)]
      [else (let ([actions (caller-tick! c now)]) (loop (+ now .5) (if (dials? actions) now dialed)))])))

(define (new-caller)
  (let ([c (make-caller)])
    (caller-say! c 0 (vector 'start 1 '() '() 'worker "/a" #f) #f)
    c))

(test "a network that became slower than at the first login is still connected through"
  (for-each
    (lambda (login)
      (let ([c (new-caller)])
        (check-equal? .5 (connected-after c 0 .3 100))
        (check-equal? #t (and (assq 'dial (caller-lost! c 100 #f)) #t))
        (check-equal? #t (and (connected-after c 100 login 60) #t))
        ;; After a good one, a login on a dead network gives way soon again.
        (caller-lost! c 300 #f)
        (check-equal? 5.0 (caller-wait c 300))))
    '(6 10 14)))

(test "a login that asks the user has no limit"
  (let ([c (new-caller)])
    (check-equal? first-login-seconds (caller-wait c 0))
    (caller-asked! c 1)
    (check-equal? '(#f ()) (list (caller-wait c 1000) (caller-tick! c 1000)))))

(define (kinds actions) (map car actions))
(define (command n) (vector 'start n '() '() 'worker "/a" #f))

(test "a command that no connection took is given up 10 seconds after it was asked, though the login still waits"
  (let ([c (make-caller)])
    (caller-asked! c 0)
    (caller-say! c 0 (command 1) 0)
    (caller-asked! c 1)
    (check-equal? 9 (caller-wait c 1))
    (check-equal? '() (caller-tick! c 9.9))
    (check-equal? (list (cons 'late (command 1))) (caller-tick! c 10))
    (check-equal? '() (caller-tick! c 1000))))

(test "one asked long before it is said has only what is left of its time"
  (let ([c (make-caller)])
    (caller-say! c 9 (command 1) 0)
    (check-equal? 1 (caller-wait c 9))))

(test "when one command comes back late, those after it are given up with it, and a read is not"
  (let ([c (make-caller)])
    (caller-say! c 0 (command 1) 0)
    (caller-connected! c 0)
    (caller-heard! c 0 welcome)
    (caller-say! c 5 (command 2) 5)
    (caller-say! c 5 (command 3) #f)
    (caller-lost! c 6 #f)
    (caller-connected! c 11)
    (check-equal? '(late late up write write write) (kinds (caller-heard! c 11 welcome)))))

(test "a new server is told of nothing the old one was, and what no connection took is named"
  (let ([c (make-caller)])
    (caller-say! c 0 (command 1) 0)
    (caller-connected! c 0)
    (caller-heard! c 0 welcome)
    (caller-lost! c 1 #f)
    (caller-say! c 2 (command 2) 2)
    (caller-connected! c 6)
    (check-equal? '((new-server 2) (up)) (caller-heard! c 6 (frame (vector 'welcome "another" 0 0))))
    (check-equal? #f (caller-wait c 6))))

(test "what makes no sense from one job ends that job alone"
  (define (part number lane bytes) (frame (vector 'part number lane #t bytes #f)))
  (define (said actions) (filter (lambda (a) (memq (car a) '(nonsense message))) actions))
  (let ([c (make-caller)])
    (caller-say! c 0 (command 1) #f)
    (caller-say! c 0 (command 2) #f)
    (caller-connected! c 0)
    (caller-heard! c 0 welcome)
    (check-equal? '((nonsense . 1)) (said (caller-heard! c 0 (part 1 1 #vu8(255)))))
    (check-equal? '((nonsense . 2)) (said (caller-heard! c 0 (part 2 2 (datum->cbor (vector 'end 1 #f))))))
    (caller-say! c 0 (command 3) #f)
    (check-equal? '((message . #(end 3 #f))) (said (caller-heard! c 0 (part 3 3 (datum->cbor (vector 'end 3 #f))))))))
