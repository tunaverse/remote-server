(library (remote-server serving)
  (export make-server serve-connection! server-notice! end-when-abandoned)
  (import (chezscheme) (only (cbor) cbor->datum) (remote-server link) (remote-server job))

  (define-record-type job
    (sealed #t)
    (fields number by (mutable inputs) (mutable stopped?) (mutable waits?)))

  ;; What one connection has yet to send. An answer that it is there goes
  ;; ahead of everything, since the other end goes by it.
  (define-record-type connection
    (sealed #t)
    (fields send close (mutable pending) (mutable answer?) (mutable answered) (mutable unsaid)))

  (define-record-type server
    (sealed #t)
    (fields id clock install-libraries! leave mutex changed jobs (mutable outgoing) (mutable incoming) (mutable greeting) (mutable connection)
            (mutable starts) (mutable notices) (mutable leaving?))
    (protocol
      (lambda (new)
        ;; CLOCK tells the seconds that a late message is judged by, and
        ;; INSTALL-LIBRARIES! is given the libraries a job came with, a list
        ;; of forms, and its import specs, before it is evaluated. LEAVE ends the server.
        (lambda (leave clock install-libraries!)
          (let ([s (new (random-id) clock install-libraries! leave (make-mutex) (make-condition) (make-eqv-hashtable)
                     (make-outgoing) (make-incoming) 0 #f '() '() #f)])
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
      (outgoing-add! (server-outgoing s) message #f)
      (changed! s)))

  ;; Tells the user TEXT, of the server and no job.
  (define (server-notice! s text)
    (with-server s
      (cond
        [(fx= 0 (server-greeting s)) (server-notices-set! s (append (server-notices s) (list text)))]
        [else
         (outgoing-add! (server-outgoing s) (vector 'notice 0 text) #f)
         (changed! s)])))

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
           (connection-unsaid-set! c 0)
           (frame (vector 'received (incoming-count (server-incoming s)) ((server-clock s))))]
          [(pair? (connection-pending c))
           (let ([f (car (connection-pending c))])
             (connection-pending-set! c (cdr (connection-pending c)))
             f)]
          [(outgoing-next! (server-outgoing s) #f)]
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
                        (for-each (lambda (text) (outgoing-add! (server-outgoing s) (vector 'notice 0 text) #f)) (server-notices s))
                        (server-notices-set! s '())
                        (connection-pending-set! c
                          (cons (frame (vector 'welcome (server-id s) (incoming-count (server-incoming s)) ((server-clock s))))
                                (outgoing-frames (server-outgoing s) #f)))
                        (server-connection-set! s c)
                        (changed! s)
                        (or old 'none))))])
      (when (connection? old) ((connection-close old)))
      (and old #t)))

  ;; Serves one connection to its end: RECEIVE returns the next bytes or
  ;; the end of file, SEND takes bytes and CLOSE ends both.
  (define (serve-connection! s receive send close)
    (let ([c (make-connection send close '() #f 0 0)] [read-frames (make-frame-reader)])
      ;; What comes after a part that came too late is not taken either:
      ;; the connection ends, and the greeting of the next one says how far
      ;; this end got.
      (define (take-part! number lane last? bytes by)
        (and (or (not by) (<= number (incoming-count (server-incoming s))) (<= ((server-clock s)) by))
             (let ([whole (incoming-take! (server-incoming s) number lane last? bytes)])
               (when whole (heed! s (cbor->datum whole) by))
               ;; An answer for each part would be hundreds for a large file.
               (connection-unsaid-set! c (fx+ (connection-unsaid c) (bytevector-length bytes)))
               (when (or last? (fx>= (connection-unsaid c) answer-bytes) (>= (seconds) (+ (connection-answered c) answer-seconds)))
                 (connection-answer?-set! c #t))
               (changed! s)
               #t)))
      ;; Whether to go on.
      (define (take! message)
        (case (vector-ref message 0)
          [(hello)
           (and (greeted s c (vector-ref message 1) (vector-ref message 2) (vector-ref message 3))
                (begin (fork-thread (lambda () (send-frames s c))) #t))]
          [(received)
           (with-server s
             (and (current? s c) (begin (outgoing-received! (server-outgoing s) (vector-ref message 1)) (changed! s) #t)))]
          [(there?)
           (with-server s (and (current? s c) (begin (connection-answer?-set! c #t) (changed! s) #t)))]
          [(goodbye) (when (with-server s (current? s c)) (leave-when-done! s void)) #f]
          ;; From the next run of a Tuna that died, or from one that gave
          ;; this server up, so it needs no greeting. The answer says that
          ;; no program is held on to any more.
          [(end) (leave-when-done! s (lambda () (guard (e [#t (void)]) (send (frame (vector 'ended)))))) #f]
          [(skip)
           (with-server s
             (and (current? s c)
                  (begin
                    (incoming-skip! (server-incoming s) (vector-ref message 1) (vector-ref message 2))
                    (connection-answer?-set! c #t)
                    (changed! s)
                    #t)))]
          [(part) (with-server s (and (current? s c) (apply take-part! (cdr (vector->list message)))))]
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
        [(>= alone seconds) (leave-when-done! s void)]
        [else
         (sleep (make-time 'time-duration 0 step))
         (loop (if (with-server s (server-connection s)) 0 (+ alone step)))])))

  ;;; Jobs

  (define (heed! s message by)
    (define (job) (hashtable-ref (server-jobs s) (vector-ref message 1) #f))
    (case (vector-ref message 0)
      [(start)
       (let ([j (make-job (vector-ref message 1) by '() #f #f)])
         (hashtable-set! (server-jobs s) (job-number j) j)
         (server-starts-set! s (append (server-starts s) (list (cons j message)))))]
      [(send) (let ([j (job)]) (when j (job-inputs-set! j (append (job-inputs j) (list (vector-ref message 2))))))]
      [(stop) (let ([j (job)]) (when j (job-stopped?-set! j #t)))]))

  (define (ended! s j ended)
    (when (with-server s
            (job-stopped?-set! j #t)
            (and (eq? j (hashtable-ref (server-jobs s) (job-number j) #f))
                 (begin (hashtable-delete! (server-jobs s) (job-number j)) (changed! s) #t)))
      (say! s (vector 'end (job-number j) ended))
      (when (with-server s (done? s)) ((server-leave s)))))

  (define (done? s) (and (server-leaving? s) (fx= 0 (hashtable-size (server-jobs s)))))

  ;; A save may be writing its file in place. A job that waits for input
  ;; gets no more, so it ends too, and LET-GO is called once all of those
  ;; have.
  (define (leave-when-done! s let-go)
    (with-server s
      (server-leaving?-set! s #t)
      (changed! s)
      (let wait-for-them ()
        (when (exists job-waits? (vector->list (hashtable-values (server-jobs s))))
          (wait s)
          (wait-for-them))))
    (let-go)
    (when (with-server s (done? s)) ((server-leave s))))

  (define (text-of c)
    (if (condition? c) (call-with-string-output-port (lambda (p) (display-condition c p))) (format "~s" c)))

  (define (holds? text part)
    (let ([n (string-length part)])
      (let loop ([i 0])
        (and (fx<= (fx+ i n) (string-length text)) (or (string=? part (substring text i (fx+ i n))) (loop (fx+ i 1)))))))

  ;; How a job ended that raised C.
  (define (raised c)
    (if (not-done? c)
        'not-done
        (let ([text (text-of c)])
          (vector 'raised
            (if (exists (lambda (part) (holds? text part)) '("o space left on device" "uota exceeded"))
                (string-append "disk full: " text)
                text)))))

  ;; A job may import a library that came with the job before it, so one
  ;; thread installs them all, in the order they came.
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
                     ((server-install-libraries! s) libraries imports)
                     (eval (if (null? imports) source `(let () (import ,@imports) ,source)) (scheme-environment)))])
            (when p
              (job-waits?-set! j (fxlogbit? 4 (procedure-arity-mask p)))
              (fork-thread (lambda () (run-job s j p names input))))))))
    (start-jobs s))

  (define (run-job s j p names input)
    (define own (get-thread-id))
    (define waits? (job-waits? j))
    (define (over?) (or (job-stopped? j) (and waits? (server-leaving? s))))
    (ended! s j
      (call/cc
        (lambda (end)
          (define (emit v)
            ;; Only the job's own thread can leave its body.
            (when (job-stopped? j) (if (eqv? own (get-thread-id)) (end 'stopped) (raise 'stopped)))
            (say! s (vector 'result (job-number j) v)))
          (define (take-input until)
            (let ([v (with-server s
                       (let next ()
                         (cond
                           [(over?) end]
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
            (when (with-server s (over?)) (end 'stopped))
            (when (and (job-by j) (> ((server-clock s)) (job-by j))) (end 'not-done))
            (start-by (job-by j))
            (if waits?
                (p names input emit receive)
                (p names input emit))
            #f))))))
