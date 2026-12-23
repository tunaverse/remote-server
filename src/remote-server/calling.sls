(library (remote-server calling)
  (export make-caller caller-say! caller-connected! caller-asked! caller-heard! caller-lost! caller-tick! caller-wait
          first-login-seconds)
  (import (chezscheme) (remote-server link))

  ;; Tuna's end of the link. Each procedure is told of one event and the
  ;; time in seconds, and returns what to do, in order:
  ;;   (dial)            start a login
  ;;   (write . BYTES)   send them through the login
  ;;   (close)           end the login
  ;;   (message . DATUM) the server says this
  ;;   (waiting), (up)   something waits for an answer, or answers come again
  ;;   (new-server)      the server ended, and every job with it
  ;;   (failed)          no login came about, so every job is given up
  ;; Rules from Eternal Terminal: each direction has one count, each end
  ;; tells the other how far it got, and a silent connection is closed.

  (define silence 5)
  (define first-login-seconds 15)

  (define-record-type caller
    (sealed #t)
    (fields (mutable phase) (mutable outgoing) (mutable incoming) (mutable read-frames) (mutable server) (mutable greeting)
            (mutable jobs) (mutable heard) (mutable asked-if-there?) (mutable dialed) (mutable user-asked?) (mutable login-seconds) (mutable timed-out?) (mutable answered))
    (protocol
      (lambda (new)
        (lambda () (new 'idle (make-outgoing) (make-incoming) #f #f 0 0 0 #f 0 #f #f #f 0)))))

  (define (waits? c) (or (> (caller-jobs c) 0) (not (outgoing-empty? (caller-outgoing c)))))

  ;; Short, so that a login begun while the network is gone gives way to
  ;; the next. But the network may have become slower than it was at first,
  ;; so after one that ran out of time each gets as long as the first did.
  (define (login-limit c)
    (let* ([taken (caller-login-seconds c)] [limit (if taken (max silence (* 3 taken)) first-login-seconds)])
      (if (caller-timed-out? c) (max limit first-login-seconds) limit)))

  (define (writes frames) (map (lambda (f) (cons 'write f)) frames))

  (define (heard! c now)
    (caller-heard-set! c now)
    (caller-asked-if-there?-set! c #f))

  (define (dial! c now)
    (caller-phase-set! c 'dialing)
    (caller-dialed-set! c now)
    (caller-user-asked?-set! c #f)
    '((dial) (waiting)))

  (define (caller-say! c now message)
    (let* ([waited? (waits? c)] [frames (outgoing-add! (caller-outgoing c) message)])
      (when (eq? (vector-ref message 0) 'start) (caller-jobs-set! c (+ (caller-jobs c) 1)))
      (case (caller-phase c)
        [(up)
         (unless waited? (heard! c now))
         (writes frames)]
        [(idle) (dial! c now)]
        [else '()])))

  ;; The user is being asked, or the server is being copied there, for as
  ;; long as that takes.
  (define (caller-asked! c now)
    (caller-user-asked?-set! c #t)
    '())

  (define (caller-connected! c now)
    (caller-phase-set! c 'greeting)
    (caller-greeting-set! c (+ (caller-greeting c) 1))
    (caller-read-frames-set! c (make-frame-reader))
    (heard! c now)
    (list (cons 'write (frame (vector 'hello (caller-greeting c) (caller-server c) (incoming-count (caller-incoming c)))))))

  (define (forget! c)
    (caller-outgoing-set! c (make-outgoing))
    (caller-incoming-set! c (make-incoming))
    (caller-jobs-set! c 0))

  (define (welcomed! c now id received)
    (let ([new? (and (caller-server c) (not (equal? id (caller-server c))))])
      (if new? (forget! c) (outgoing-received! (caller-outgoing c) received))
      (unless (or (caller-login-seconds c) (caller-user-asked? c)) (caller-login-seconds-set! c (- now (caller-dialed c))))
      (caller-server-set! c id)
      (caller-timed-out?-set! c #f)
      (caller-phase-set! c 'up)
      (append (if new? '((new-server)) '()) '((up)) (writes (outgoing-after (caller-outgoing c) 0)))))

  (define (caller-heard! c now bytes)
    (heard! c now)
    (let next ([data ((caller-read-frames c) bytes)] [answer? #f] [actions '()])
      (if (null? data)
          (append (apply append (reverse actions))
            (if (and answer? (begin (caller-answered-set! c now) #t)) (list (cons 'write (frame (vector 'received (incoming-count (caller-incoming c)))))) '()))
          (let ([d (car data)])
            (case (vector-ref d 0)
              [(welcome) (next (cdr data) answer? (cons (welcomed! c now (vector-ref d 1) (vector-ref d 2)) actions))]
              [(received) (outgoing-received! (caller-outgoing c) (vector-ref d 1)) (next (cdr data) answer? actions)]
              [(part)
               (let-values ([(message whole?) (incoming-take! (caller-incoming c) (vector-ref d 1) (vector-ref d 2) (vector-ref d 3))])
                 (when (and whole? (eq? (vector-ref message 0) 'end)) (caller-jobs-set! c (- (caller-jobs c) 1)))
                 (next (cdr data) (or answer? whole? (>= now (+ (caller-answered c) answer-seconds))) (if whole? (cons (list (cons 'message message)) actions) actions)))]
              [else (error 'caller-heard! "not a message of the link" d)])))))

  ;; REFUSED? when another login would be refused too.
  (define (caller-lost! c now refused?)
    (cond
      [(or refused? (not (caller-server c)))
       (forget! c)
       (caller-server-set! c #f)
       (caller-phase-set! c 'idle)
       '((failed))]
      [(not (waits? c)) (caller-phase-set! c 'idle) '()]
      [(>= now (+ (caller-dialed c) silence)) (dial! c now)]
      [else (caller-phase-set! c 'resting) '((waiting))]))

  (define (due c)
    (case (caller-phase c)
      [(dialing) (and (not (caller-user-asked? c)) (+ (caller-dialed c) (login-limit c)))]
      [(greeting) (+ (caller-heard c) silence)]
      [(up) (and (waits? c) (+ (caller-heard c) (if (caller-asked-if-there? c) silence (/ silence 2))))]
      [(resting) (+ (caller-dialed c) silence)]
      [else #f]))

  (define (caller-wait c now)
    (let ([at (due c)]) (and at (max 0 (- at now)))))

  (define (caller-tick! c now)
    (let ([at (due c)])
      (cond
        [(or (not at) (< now at)) '()]
        [(eq? (caller-phase c) 'resting) (dial! c now)]
        [(and (eq? (caller-phase c) 'up) (not (caller-asked-if-there? c)))
         (caller-asked-if-there?-set! c #t)
         (list (cons 'write (frame (vector 'there?))))]
        [else
         (when (eq? (caller-phase c) 'dialing) (caller-timed-out?-set! c #t))
         (cons '(close) (caller-lost! c now #f))]))))
