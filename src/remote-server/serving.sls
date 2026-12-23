(library (remote-server serving)
  (export make-server serve-connection! end-when-abandoned)
  (import (chezscheme) (remote-server link))

  (define-record-type job
    (sealed #t)
    (fields number (mutable inputs) (mutable stopped?)))

  ;; What one connection has yet to send. An answer that it is there goes
  ;; ahead of everything, since the other end goes by it.
  (define-record-type connection
    (sealed #t)
    (fields send close (mutable pending) (mutable answer?) (mutable answered)))

  (define-record-type server
    (sealed #t)
    (fields id leave mutex changed jobs (mutable outgoing) (mutable incoming) (mutable greeting) (mutable connection)
            (mutable starts) (mutable leaving?))
    (protocol
      (lambda (new)
        (lambda (leave)
          (let ([s (new (random-id) leave (make-mutex) (make-condition) (make-eqv-hashtable) (make-outgoing) (make-incoming) 0 #f '() #f)])
            (fork-thread (lambda () (start-jobs s)))
            s)))))

  (define-syntax with-server
    (syntax-rules ()
      [(_ s e1 e2 ...) (with-mutex (server-mutex s) e1 e2 ...)]))

  (define (random-id)
    (format "~(~x~)" (bytevector-uint-ref (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 16))) 0 'big 16)))

  (define (changed! s) (condition-broadcast (server-changed s)))

  (define (seconds) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))

  (define (wait s) (condition-wait (server-changed s) (server-mutex s)))

  (define (say! s message)
    (with-server s
      (let ([frames (outgoing-add! (server-outgoing s) message)] [c (server-connection s)])
        (when c (connection-pending-set! c (append (connection-pending c) frames))))
      (changed! s)))

  ;;; Connections

  (define (current? s c) (eq? c (server-connection s)))

  (define (next-frame s c)
    (with-server s
      (let next ()
        (cond
          [(not (current? s c)) #f]
          [(connection-answer? c)
           (connection-answer?-set! c #f)
           (connection-answered-set! c (seconds))
           (frame (vector 'received (incoming-count (server-incoming s))))]
          [(pair? (connection-pending c))
           (let ([f (car (connection-pending c))])
             (connection-pending-set! c (cdr (connection-pending c)))
             f)]
          [else (wait s) (next)]))))

  (define (send-frames s c)
    (let loop ()
      (let ([f (next-frame s c)])
        (when (and f (guard (e [#t #f]) ((connection-send c) f) #t))
          (loop)))))

  (define (begin-again! s)
    (vector-for-each (lambda (j) (job-stopped?-set! j #t)) (hashtable-values (server-jobs s)))
    (hashtable-clear! (server-jobs s))
    (server-starts-set! s '())
    (server-outgoing-set! s (make-outgoing))
    (server-incoming-set! s (make-incoming)))

  ;; The highest greeting wins, since one sent through an older connection
  ;; may arrive after it.
  (define (greeted s c greeting id received)
    (let ([old (with-server s
                 (and (not (server-leaving? s)) (> greeting (server-greeting s))
                      (let ([old (server-connection s)])
                        (server-greeting-set! s greeting)
                        (if (equal? id (server-id s)) (outgoing-received! (server-outgoing s) received) (begin-again! s))
                        (connection-pending-set! c
                          (cons (frame (vector 'welcome (server-id s) (incoming-count (server-incoming s))))
                                (outgoing-after (server-outgoing s) 0)))
                        (server-connection-set! s c)
                        (changed! s)
                        (or old 'none))))])
      (when (connection? old) ((connection-close old)))
      (and old #t)))

  ;; Serves one connection to its end: RECEIVE returns the next bytes or
  ;; the end of file, SEND takes bytes and CLOSE ends both.
  (define (serve-connection! s receive send close)
    (let ([c (make-connection send close '() #f 0)] [read-frames (make-frame-reader)])
      ;; Whether to go on.
      (define (take! message)
        (case (vector-ref message 0)
          [(hello)
           (and (greeted s c (vector-ref message 1) (vector-ref message 2) (vector-ref message 3))
                (begin (fork-thread (lambda () (send-frames s c))) #t))]
          [(received)
           (with-server s
             (and (current? s c) (begin (outgoing-received! (server-outgoing s) (vector-ref message 1)) #t)))]
          [(there?)
           (with-server s (and (current? s c) (begin (connection-answer?-set! c #t) (changed! s) #t)))]
          [(goodbye) (when (with-server s (current? s c)) (leave-when-done! s)) #f]
          [(part)
           (with-server s
             (and (current? s c)
                  (let-values ([(whole whole?)
                                (incoming-take! (server-incoming s) (vector-ref message 1) (vector-ref message 2) (vector-ref message 3))])
                    (when whole? (heed! s whole))
                    ;; An answer for each part would be hundreds for a large file.
                    (when (or (vector-ref message 2) (>= (seconds) (+ (connection-answered c) answer-seconds)))
                      (connection-answer?-set! c #t))
                    (changed! s)
                    #t)))]
          [else #f]))
      (guard (e [#t (display-condition e (console-error-port)) (newline (console-error-port))])
        (let loop ()
          (let ([bytes (guard (e [#t (eof-object)]) (receive))])
            (when (and (bytevector? bytes) (for-all take! (read-frames bytes)))
              (loop)))))
      (with-server s
        (when (current? s c)
          (server-connection-set! s #f)
          (changed! s)))
      (close)))

  ;; A Tuna that never says goodbye, as when its computer is switched off,
  ;; would leave its server here for ever.
  (define (end-when-abandoned s seconds)
    (define step 60)
    (let loop ([alone 0])
      (cond
        [(>= alone seconds) (leave-when-done! s)]
        [else
         (sleep (make-time 'time-duration 0 step))
         (loop (if (with-server s (server-connection s)) 0 (+ alone step)))])))

  ;;; Jobs

  (define (heed! s message)
    (define (job) (hashtable-ref (server-jobs s) (vector-ref message 1) #f))
    (case (vector-ref message 0)
      [(start)
       (let ([j (make-job (vector-ref message 1) '() #f)])
         (hashtable-set! (server-jobs s) (job-number j) j)
         (server-starts-set! s (append (server-starts s) (list (cons j message)))))]
      [(send) (let ([j (job)]) (when j (job-inputs-set! j (append (job-inputs j) (list (vector-ref message 2))))))]
      [(stop) (let ([j (job)]) (when j (job-stopped?-set! j #t)))]))

  (define (ended! s j ended)
    (when (with-server s
            (and (eq? j (hashtable-ref (server-jobs s) (job-number j) #f))
                 (begin (hashtable-delete! (server-jobs s) (job-number j)) #t)))
      (say! s (vector 'end (job-number j) ended))
      (when (with-server s (done? s)) ((server-leave s)))))

  (define (done? s) (and (server-leaving? s) (fx= 0 (hashtable-size (server-jobs s)))))

  ;; A save may be writing its file in place. A job that waits for input
  ;; gets no more, so it ends too.
  (define (leave-when-done! s)
    (when (with-server s
            (server-leaving?-set! s #t)
            (changed! s)
            (done? s))
      ((server-leave s))))

  (define (raised c)
    (vector 'raised
      (if (condition? c) (call-with-string-output-port (lambda (p) (display-condition c p))) (format "~s" c))))

  ;; A job may import a library that came with the job before it, so one
  ;; thread compiles them all, in the order they came.
  (define (start-jobs s)
    (let ([start (with-server s
                   (let next ()
                     (if (null? (server-starts s))
                         (begin (wait s) (next))
                         (let ([start (car (server-starts s))])
                           (server-starts-set! s (cdr (server-starts s)))
                           start))))])
      (let ([j (car start)])
        (let-values ([(what number libraries imports source names input) (apply values (vector->list (cdr start)))])
          (let ([p (guard (c [#t (ended! s j (raised c)) #f])
                     (for-each (lambda (form) (eval form (interaction-environment))) libraries)
                     (eval (if (null? imports) source `(let () (import ,@imports) ,source)) (scheme-environment)))])
            (when p (fork-thread (lambda () (run-job s j p names input))))))))
    (start-jobs s))

  (define (run-job s j p names input)
    (ended! s j
      (call/cc
        (lambda (end)
          (define (emit v)
            (when (job-stopped? j) (end 'stopped))
            (say! s (vector 'result (job-number j) v)))
          (define (take-input until)
            (let ([v (with-server s
                       (let next ()
                         (cond
                           [(or (job-stopped? j) (server-leaving? s)) end]
                           [(pair? (job-inputs j))
                            (let ([v (car (job-inputs j))])
                              (job-inputs-set! j (cdr (job-inputs j)))
                              v)]
                           [(condition-wait (server-changed s) (server-mutex s) until) (next)]
                           [else (eof-object)])))])
              (if (eq? v end) (end 'stopped) v)))
          (define receive
            (case-lambda
              [() (take-input #f)]
              [(seconds)
               (let ([ns (exact (round (* seconds 1000000000)))])
                 (take-input (add-duration (current-time 'time-utc)
                               (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000)))))]))
          (guard (c [#t (raised c)])
            (if (fxlogbit? 4 (procedure-arity-mask p))
                (p names input emit receive)
                (p names input emit))
            #f))))))
