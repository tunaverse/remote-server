(import (chezscheme) (test) (remote-server calling) (remote-server link))

(define welcome (frame (vector 'welcome "a-server" 0)))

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
    (caller-say! c 0 (vector 'start 1 '() '() 'worker "/a" #f))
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
