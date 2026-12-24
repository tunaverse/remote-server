(import (chezscheme) (test) (remote-server calling) (remote-server link) (only (cbor) cbor->datum datum->cbor))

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
    (check-equal? '(late late up write) (kinds (caller-heard! c 11 welcome)))))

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

(define (key job v) (vector 'send job v))

;; A caller whose jobs 1 and 2 run on a server that has all it was sent.
(define (with-two-jobs)
  (let ([c (make-caller)])
    (caller-say! c 0 (command 1) #f)
    (caller-say! c 0 (command 2) #f)
    (caller-connected! c 0)
    (caller-heard! c 0 welcome)
    (caller-heard! c 0 (frame (vector 'received 2 0)))
    c))

;; The connection ends at FROM and another comes about at TO, where the
;; server has RECEIVED parts.
(define (reconnect! c from to received)
  (caller-lost! c from #f)
  (caller-connected! c to)
  (caller-heard! c to (frame (vector 'welcome "a-server" received to 'answers-each-part))))

;; The values that ACTIONS write as parts, and how many taken back.
(define (written actions)
  (map (lambda (a)
         (let ([d (car ((make-frame-reader) (cdr a)))])
           (if (eq? 'part (vector-ref d 0)) (vector-ref (cbor->datum (vector-ref d 4)) 2) (vector-ref d 0))))
    (filter (lambda (a) (eq? 'write (car a))) actions)))

(define (losses actions) (filter (lambda (a) (memq (car a) '(late unknown))) actions))

(test "after a lost key its job is sent no other until the user goes on, also those said before he could hear of it; another job is"
  (let ([c (with-two-jobs)])
    (caller-lost! c 5 #f)
    (caller-connected! c 8)
    (check-equal? '() (caller-say! c 8 (key 1 "a") 8))
    (check-equal? (list (cons 'late (key 1 "a"))) (losses (caller-tick! c 18)))
    (check-equal? (list (cons 'late (key 1 "b"))) (caller-say! c 18 (key 1 "b") 18))
    (check-equal? '() (caller-say! c 18 (key 2 "c") 18))
    (check-equal? '("c") (written (reconnect! c 18 19 2)))
    (check-equal? (list (cons 'late (key 1 "d"))) (caller-say! c 19 (key 1 "d") 19))
    (check-equal? '() (caller-go-on! c 1))
    (check-equal? '("e") (written (caller-say! c 20 (key 1 "e") 20)))))

(test "one that no answer came for is given up with one that is late, so that what is typed after going on depends on neither"
  (let ([c (with-two-jobs)])
    (check-equal? '("a") (written (caller-say! c 1 (key 1 "a") 1)))
    (caller-lost! c 6 #f)
    (caller-say! c 6 (key 1 "b") 6)
    (check-equal? (list (cons 'unknown (key 1 "a")) (cons 'late (key 1 "b"))) (losses (caller-tick! c 16)))
    (caller-go-on! c 1)
    (caller-say! c 17 (key 1 "c") 17)
    (check-equal? '(skip "c") (written (reconnect! c 17 18 2)))))

(test "keys on their way to a server that ended are not known to have been taken, others were not, and its jobs are sent no more"
  (let ([c (with-two-jobs)])
    (caller-say! c 1 (key 1 "a") 1)
    (caller-lost! c 2 #f)
    (caller-say! c 2 (key 1 "b") 2)
    (caller-connected! c 6)
    (check-equal? (list (cons 'unknown (key 1 "a")) (cons 'late (key 1 "b")) '(new-server) '(up))
      (caller-heard! c 6 (frame (vector 'welcome "another" 0 0))))
    (check-equal? (list (cons 'late (key 1 "c"))) (caller-say! c 6 (key 1 "c") 6))))

(test "a key that had waited too long before it was said is not sent, and the connection stays"
  (let ([c (with-two-jobs)])
    (check-equal? (list (cons 'late (key 1 "a"))) (caller-say! c 12 (key 1 "a") 1))
    (check-equal? (list (cons 'late (key 1 "b"))) (caller-say! c 12 (key 1 "b") 12))
    (check-equal? '("c") (written (caller-say! c 12 (key 2 "c") 12)))))

(test "what may be dropped is dropped when it is late with nobody told, nothing waits for the user, and it goes while keys are refused"
  (let ([c (with-two-jobs)])
    (caller-lost! c 1 #f)
    (caller-say-or-drop! c 1 (key 1 "answer") 1)
    (caller-connected! c 7)
    (caller-say! c 7 (key 1 "a") 7)
    (check-equal? '() (losses (caller-tick! c 11.5)))
    (check-equal? '("a") (written (reconnect! c 11.5 12 2)))
    (caller-say! c 12 (key 1 "late") 1)
    (check-equal? '("answer") (written (caller-say-or-drop! c 12 (key 1 "answer") 12)))
    (check-equal? '() (caller-say-or-drop! c 12 (key 3 "to no job") 12))))
