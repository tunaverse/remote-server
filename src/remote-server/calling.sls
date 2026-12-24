(library (remote-server calling)
  (export make-caller caller-say! caller-connected! caller-asked! caller-heard! caller-lost! caller-tick! caller-wait
          first-login-seconds)
  (import (chezscheme) (remote-server link) (only (cbor) cbor->datum invalid-cbor?))

  ;; Tuna's end of the link. Each procedure is told of one event and the
  ;; time in seconds, and returns what to do, in order:
  ;;   (dial)             start a login
  ;;   (write . BYTES)    send them through the login
  ;;   (close)            end the login
  ;;   (message . DATUM)  the server says this
  ;;   (nonsense . JOB)   what the server says of that job is no message
  ;;   (late . DATUM)     what was to be said was not, since it was too late
  ;;   (waiting), (up)    something waits for an answer, or answers come again
  ;;   (new-server . JOBS) the server ended, and every job with it; that of
  ;;                      JOBS never reached it
  ;;   (failed . JOBS)    no login came about, so every job is given up
  ;; Rules from Eternal Terminal: each direction has one count, each end
  ;; tells the other how far it got, and a silent connection is closed.

  (define silence 5)
  (define first-login-seconds 15)

  (define-record-type caller
    (sealed #t)
    (fields (mutable phase) (mutable outgoing) (mutable incoming) (mutable read-frames) (mutable server) (mutable greeting)
            jobs (mutable heard) (mutable asked-if-there?) (mutable dialed) (mutable user-asked?) (mutable login-seconds) (mutable timed-out?)
            (mutable answered) (mutable unsaid) (mutable clock-ahead))
    (protocol
      (lambda (new)
        (lambda () (new 'idle (make-outgoing) (make-incoming) #f #f 0 (make-eqv-hashtable) 0 #f 0 #f #f #f 0 0 0)))))

  (define (waits? c) (or (fx> (hashtable-size (caller-jobs c)) 0) (not (outgoing-empty? (caller-outgoing c)))))

  (define (over! c job) (hashtable-delete! (caller-jobs c) job))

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

  ;; The server's clock when it last spoke, and what has passed here since.
  ;; It spoke before it was heard, so this can be early and never late.
  (define (deadline c)
    (lambda (asked) (+ asked (caller-clock-ahead c) late-after)))

  (define (clock-told! c now clock) (caller-clock-ahead-set! c (- clock now)))

  (define (pump! c)
    (let ([deadline (deadline c)])
      (let loop ([frames '()])
        (let ([f (outgoing-next! (caller-outgoing c) deadline)])
          (if f (loop (cons f frames)) (writes (reverse frames)))))))

  ;; ASKED is when the user asked, for a message that must not come late.
  (define (caller-say! c now message asked)
    (let ([waited? (waits? c)])
      (outgoing-add! (caller-outgoing c) message asked)
      (when (eq? (vector-ref message 0) 'start) (hashtable-set! (caller-jobs c) (vector-ref message 1) #t))
      (case (caller-phase c)
        [(up)
         (unless waited? (heard! c now))
         (pump! c)]
        [(idle) (dial! c now)]
        [else '()])))

  (define (late-at e) (+ (entry-asked e) late-after))

  ;; One command without the one before it could be a commit without its
  ;; staging, so when one is late all that DROP? holds of go.
  (define (drop-late! c now drop?)
    (if (exists (lambda (e) (and (drop? e) (>= now (late-at e)))) (outgoing-in-time (caller-outgoing c)))
        (map (lambda (message)
               (when (eq? (vector-ref message 0) 'start) (over! c (vector-ref message 1)))
               (cons 'late message))
             (outgoing-drop! (caller-outgoing c) drop?))
        '()))

  (define (unwritten? e) (not (entry-written? e)))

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

  ;; Returns the jobs that no connection took.
  (define (forget! c)
    (let ([unwritten (map (lambda (m) (vector-ref m 1))
                       (filter (lambda (m) (eq? 'start (vector-ref m 0))) (outgoing-unwritten (caller-outgoing c))))])
      (caller-outgoing-set! c (make-outgoing))
      (caller-incoming-set! c (make-incoming))
      (hashtable-clear! (caller-jobs c))
      unwritten))

  (define (welcomed! c now id received clock)
    (let* ([new? (and (caller-server c) (not (equal? id (caller-server c))))]
           [ended (cond
                    [new? (list (cons 'new-server (forget! c)))]
                    [else
                     (outgoing-received! (caller-outgoing c) received)
                     (drop-late! c now (lambda (e) #t))])])
      (clock-told! c now clock)
      (unless (or (caller-login-seconds c) (caller-user-asked? c)) (caller-login-seconds-set! c (- now (caller-dialed c))))
      (caller-server-set! c id)
      (caller-timed-out?-set! c #f)
      (caller-phase-set! c 'up)
      (append ended '((up)) (writes (outgoing-frames (caller-outgoing c) (deadline c))) (pump! c))))

  ;; What makes no sense within one job's lane ends that job and no other.
  (define (message-of bytes lane)
    (guard (c [(invalid-cbor? c) (cons 'nonsense lane)])
      (let ([message (cbor->datum bytes)])
        (if (and (vector? message) (fx= (vector-length message) 3) (memq (vector-ref message 0) '(result end notice))
                 (eqv? lane (vector-ref message 1)))
            (cons 'message message)
            (cons 'nonsense lane)))))

  (define (caller-heard! c now bytes)
    (heard! c now)
    (let next ([data ((caller-read-frames c) bytes)] [answer? #f] [actions '()])
      (if (null? data)
          (append (apply append (reverse actions))
            (cond
              [answer?
               (caller-answered-set! c now)
               (caller-unsaid-set! c 0)
               (list (cons 'write (frame (vector 'received (incoming-count (caller-incoming c))))))]
              [else '()]))
          (let ([d (car data)])
            (define (then answer? . more) (next (cdr data) answer? (append (reverse more) actions)))
            (case (vector-ref d 0)
              [(welcome) (then answer? (welcomed! c now (vector-ref d 1) (vector-ref d 2) (vector-ref d 3)))]
              [(received)
               (clock-told! c now (vector-ref d 2))
               (outgoing-received! (caller-outgoing c) (vector-ref d 1))
               (then answer? (pump! c))]
              [(part)
               (let* ([lane (vector-ref d 2)] [part (vector-ref d 4)]
                      [bytes (incoming-take! (caller-incoming c) (vector-ref d 1) lane (vector-ref d 3) part)]
                      [action (and bytes (message-of bytes lane))])
                 (caller-unsaid-set! c (fx+ (caller-unsaid c) (bytevector-length part)))
                 (when (and action (or (eq? (car action) 'nonsense) (eq? (vector-ref (cdr action) 0) 'end))) (over! c lane))
                 (then (or answer? (and action #t) (fx>= (caller-unsaid c) answer-bytes) (>= now (+ (caller-answered c) answer-seconds)))
                   (if action (list action) '())))]
              [else (error 'caller-heard! "not a message of the link" d)])))))

  ;; REFUSED? when another login would be refused too.
  (define (caller-lost! c now refused?)
    (cond
      [(or refused? (not (caller-server c)))
       (let ([unwritten (forget! c)])
         (caller-server-set! c #f)
         (caller-phase-set! c 'idle)
         (list (cons 'failed unwritten)))]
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

  ;; When the first message that no connection has taken is late, so that
  ;; the user hears at once that it was not done.
  (define (first-late c)
    (let ([times (map late-at (filter unwritten? (outgoing-in-time (caller-outgoing c))))])
      (and (pair? times) (apply min times))))

  (define (caller-wait c now)
    (let ([times (filter values (list (due c) (first-late c)))])
      (and (pair? times) (max 0 (- (apply min times) now)))))

  (define (caller-tick! c now)
    (append (drop-late! c now unwritten?)
      (let ([at (due c)])
        (cond
          [(or (not at) (< now at)) '()]
          [(eq? (caller-phase c) 'resting) (dial! c now)]
          [(and (eq? (caller-phase c) 'up) (not (caller-asked-if-there? c)))
           (caller-asked-if-there?-set! c #t)
           (list (cons 'write (frame (vector 'there?))))]
          [else
           (when (eq? (caller-phase c) 'dialing) (caller-timed-out?-set! c #t))
           (cons '(close) (caller-lost! c now #f))])))))
