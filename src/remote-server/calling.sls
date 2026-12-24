(library (remote-server calling)
  (export make-caller caller-say! caller-say-or-drop! caller-go-on! caller-connected! caller-asked! caller-heard! caller-lost! caller-tick! caller-wait
          first-login-seconds)
  (import (chezscheme) (remote-server link) (only (cbor) cbor->datum invalid-cbor?))

  ;; Tuna's end of the link. Each procedure is told of one event and the
  ;; time in seconds, and returns what to do, in order:
  ;;   (dial)             start a login
  ;;   (write . BYTES)    send them through the login
  ;;   (close)            end the login
  ;;   (message . DATUM)  the server says this
  ;;   (nonsense . JOB)   what the server says of that job is no message
  ;;   (late . DATUM)     what was to be said was not, and is not going to
  ;;                      be: it is too late, or something before it was
  ;;   (unknown . DATUM)  whether the server took it will never be known
  ;;   (waiting), (up)    something waits for an answer, or answers come again
  ;;   (new-server . JOBS) the server ended, and every job with it; that of
  ;;                      JOBS never reached it
  ;;   (failed . JOBS)    no login came about, so every job is given up
  ;; Of a (send JOB VALUE) that must not come late, late and unknown also
  ;; mean that the job is sent no other until caller-go-on!, since what the
  ;; user typed next was typed after it.
  ;; Rules from Eternal Terminal: each direction has one count, each end
  ;; tells the other how far it got, and a silent connection is closed.

  (define silence 5)
  (define first-login-seconds 15)

  (define-record-type caller
    (sealed #t)
    (fields (mutable phase) (mutable outgoing) (mutable incoming) (mutable read-frames) (mutable server) (mutable greeting)
            jobs answers (mutable heard) (mutable asked-if-there?) (mutable dialed) (mutable user-asked?) (mutable login-seconds)
            (mutable timed-out?) (mutable clock-ahead))
    (protocol
      (lambda (new)
        ;; Of each job that runs, JOBS has whether it may be sent what must
        ;; not come late, running or refused.
        (lambda () (new 'idle (make-outgoing) (make-incoming) #f #f 0 (make-eqv-hashtable) (make-answers) 0 #f 0 #f #f #f 0)))))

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

  (define (pump! c now)
    (let ([deadline (deadline c)])
      (let loop ([frames '()])
        (let ([f (outgoing-next! (caller-outgoing c) now deadline)])
          (if f (loop (cons f frames)) (writes (reverse frames)))))))

  ;; ASKED is when the user asked, for a message that must not come late.
  (define (caller-say! c now message asked)
    (let ([send? (eq? (vector-ref message 0) 'send)])
      (if (and asked send? (not (eq? 'running (state c message))))
          (list (cons 'late message))
          (add! c now message asked #f))))

  ;; For what the user did not ask for himself, such as an answer to a
  ;; program's question: when it is late nobody is told, and all else goes
  ;; on.
  (define (caller-say-or-drop! c now message asked)
    (if (state c message) (add! c now message asked #t) '()))

  ;; Once the user knows that something sent to JOB was lost.
  (define (caller-go-on! c job)
    (when (hashtable-contains? (caller-jobs c) job) (hashtable-set! (caller-jobs c) job 'running))
    '())

  (define (state c message) (hashtable-ref (caller-jobs c) (vector-ref message 1) #f))

  (define (add! c now message asked lone?)
    (let ([waited? (waits? c)])
      (outgoing-add! (caller-outgoing c) message asked lone?)
      (when (eq? (vector-ref message 0) 'start) (hashtable-set! (caller-jobs c) (vector-ref message 1) 'running))
      ;; It may have waited long before it was said.
      (let ([lost (drop-late! c now)])
        (append lost
          (case (caller-phase c)
            [(up)
             (unless waited? (heard! c now))
             (pump! c now)]
            [(idle) (if (waits? c) (dial! c now) '())]
            [else '()])))))

  (define (late-at e) (+ (entry-asked e) late-after))

  ;; Tells of each message once, and has the jobs of those that were sent
  ;; to one refuse the next.
  (define (lost! c how entries)
    (map (lambda (e)
           (let* ([message (entry-message e)] [job (vector-ref message 1)])
             (case (vector-ref message 0)
               [(start) (over! c job)]
               [(send) (when (state c message) (hashtable-set! (caller-jobs c) job 'refused))])
             (cons how message)))
      (filter (lambda (e) (and (entry-last? e) (not (entry-lone? e)))) entries)))

  ;; One command without the one before it could be a commit without its
  ;; staging, so when one is late all that no connection has taken go. What
  ;; was sent before to a job that loses something then, and was never
  ;; answered, is given up too: the user is told of all that is in doubt at
  ;; once, and what he types after that depends on none of it.
  (define (drop-late! c now)
    (let*-values ([(late?) (lambda (e) (>= now (late-at e)))]
                  [(written unwritten) (partition entry-written? (outgoing-in-time (caller-outgoing c)))]
                  [(all?) (exists (lambda (e) (and (late? e) (not (entry-lone? e)))) unwritten)]
                  [(late) (filter (lambda (e) (if (entry-lone? e) (late? e) all?)) unwritten)]
                  [(told) (lost! c 'late late)]
                  [(doubtful)
                   (filter (lambda (e) (and (not (entry-lone? e)) (eq? 'send (vector-ref (entry-message e) 0)) (eq? 'refused (state c (entry-message e)))))
                     written)])
      (when (pair? late) (outgoing-drop! (caller-outgoing c) (append doubtful late)))
      (append (if (pair? late) (lost! c 'unknown doubtful) '()) told)))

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
    (list (cons 'write
            (frame (vector 'hello (caller-greeting c) (caller-server c) (incoming-count (caller-incoming c)) answers-each-part)))))

  ;; What the user must be told of what was sent to the jobs, and KIND
  ;; with the jobs that never reached the server.
  (define (forget! c kind)
    (let*-values ([(o) (caller-outgoing c)]
                  [(written unwritten) (partition entry-written?
                                         (filter (lambda (e) (eq? 'send (vector-ref (entry-message e) 0))) (outgoing-in-time o)))]
                  [(sends) (append (lost! c 'unknown written) (lost! c 'late unwritten))]
                  [(starts) (filter (lambda (m) (eq? 'start (vector-ref m 0))) (outgoing-unwritten o))])
      (caller-outgoing-set! c (make-outgoing))
      (caller-incoming-set! c (make-incoming))
      (hashtable-clear! (caller-jobs c))
      (append sends (list (cons kind (map (lambda (m) (vector-ref m 1)) starts))))))

  (define (welcomed! c now id received clock answers-each-part?)
    (let ([lost (if (and (caller-server c) (not (equal? id (caller-server c)))) (forget! c 'new-server) '())])
      (outgoing-again! (caller-outgoing c) received answers-each-part?)
      (clock-told! c now clock)
      (unless (or (caller-login-seconds c) (caller-user-asked? c)) (caller-login-seconds-set! c (- now (caller-dialed c))))
      (caller-server-set! c id)
      (caller-timed-out?-set! c #f)
      (caller-phase-set! c 'up)
      (let* ([late (drop-late! c now)] [writes (pump! c now)])
        (append lost late '((up)) writes))))

  (define (answer! c now)
    (let ([due (answers-due (caller-answers c))])
      (cond
        [(and due (>= now due) (eq? 'up (caller-phase c)))
         (answers-given! (caller-answers c) now)
         (list (cons 'write (frame (vector 'received (incoming-count (caller-incoming c))))))]
        [else '()])))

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
    (let next ([data ((caller-read-frames c) bytes)] [actions '()])
      (if (null? data)
          (append (apply append (reverse actions)) (answer! c now))
          (let ([d (car data)])
            (define (then more) (next (cdr data) (cons more actions)))
            (case (vector-ref d 0)
              [(welcome)
               (then (welcomed! c now (vector-ref d 1) (vector-ref d 2) (vector-ref d 3)
                       (and (fx> (vector-length d) 4) (eq? answers-each-part (vector-ref d 4)))))]
              [(received)
               (clock-told! c now (vector-ref d 2))
               (outgoing-received! (caller-outgoing c) (vector-ref d 1) now)
               (then (pump! c now))]
              [(part)
               (let* ([lane (vector-ref d 2)] [part (vector-ref d 4)]
                      [bytes (incoming-take! (caller-incoming c) (vector-ref d 1) lane (vector-ref d 3) part)]
                      [action (and bytes (message-of bytes lane))])
                 (answers-part! (caller-answers c) part)
                 (when (and action (or (eq? (car action) 'nonsense) (eq? (vector-ref (cdr action) 0) 'end))) (over! c lane))
                 (then (if action (list action) '())))]
              [else (error 'caller-heard! "not a message of the link" d)])))))

  ;; REFUSED? when another login would be refused too.
  (define (caller-lost! c now refused?)
    (cond
      [(or refused? (not (caller-server c)))
       (caller-server-set! c #f)
       (caller-phase-set! c 'idle)
       (forget! c 'failed)]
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
    (let ([times (map late-at (remp entry-written? (outgoing-in-time (caller-outgoing c))))])
      (and (pair? times) (apply min times))))

  (define (caller-wait c now)
    (let ([times (filter values (list (due c) (first-late c) (and (eq? 'up (caller-phase c)) (answers-due (caller-answers c)))))])
      (and (pair? times) (max 0 (- (apply min times) now)))))

  (define (caller-tick! c now)
    (let* ([late (drop-late! c now)] [answer (answer! c now)] [at (due c)])
      (append late answer
        (cond
          [(or (not at) (< now at)) '()]
          [(eq? (caller-phase c) 'resting) (dial! c now)]
          [(and (eq? (caller-phase c) 'up) (not (caller-asked-if-there? c)))
           (caller-asked-if-there?-set! c #t)
           (list (cons 'write (frame (vector 'there?))))]
          [else
           (when (eq? (caller-phase c) 'dialing) (caller-timed-out?-set! c #t))
           (cons '(close) (caller-lost! c now #f))])))))
