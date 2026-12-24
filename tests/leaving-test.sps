(import (chezscheme) (test) (line) (remote-server serving) (remote-server link) (remote-server job) (only (cbor) cbor->datum))

(define (wait-ms ms) (sleep (make-time 'time-duration (* ms 1000000) 0)))

(define-syntax wait-until
  (syntax-rules () [(_ e) (let loop ([n 0]) (unless (or e (= n 500)) (wait-ms 10) (loop (+ n 1))))]))

;; A server that is sent MESSAGES as they are given.
(define (served left!) (served-with left! install-in-memory! void))

(define (served-with left! install! say!)
  (define m (make-mutex)) (define changed (make-condition)) (define chunks '())
  (define s (make-server left! clock-with-sleep install!))
  (define (receive)
    (with-mutex m
      (let next ()
        (if (null? chunks)
            (begin (condition-wait changed m) (next))
            (let ([chunk (car chunks)]) (set! chunks (cdr chunks)) chunk)))))
  (define (send! bytes) (with-mutex m (set! chunks (append chunks (list bytes))) (condition-broadcast changed)))
  (fork-thread (lambda () (serve-connection! s receive say! void)))
  (send! (frame (vector 'hello 1 #f 0)))
  send!)

(define file "build/leaving")

(define (text) (if (file-exists? file) (call-with-input-file file read) #f))

(define (frames-of o deadline)
  (let ([f (outgoing-next! o 0 deadline)]) (if f (cons f (frames-of o deadline)) '())))

(define start
  (case-lambda
    [(o number worker) (outgoing-add! o (vector 'start number '() '((chezscheme)) worker file #f) #f #f) (frames-of o #f)]
    ;; As one that must have begun BY that second of the server's clock.
    [(o number worker by)
     (outgoing-add! o (vector 'start number '() '((chezscheme) (remote-server job)) worker file #f) by #f)
     (frames-of o values)]))

(test "a goodbye lets the job that is writing end, and a job that waits for input keeps nothing alive"
  (when (file-exists? file) (delete-file file))
  (let* ([left #f] [send! (served (lambda () (set! left (text))))] [o (make-outgoing)])
    (for-each send!
      (start o 1 '(lambda (name input emit)
                    (call-with-output-file name (lambda (p) (write 'part p)))
                    (sleep (make-time 'time-duration 500000000 0))
                    (call-with-output-file name (lambda (p) (write 'whole p)) 'replace))))
    (for-each send! (start o 2 '(lambda (name input emit receive) (receive))))
    (wait-until (text))
    (send! (frame (vector 'goodbye)))
    (wait-ms 100)
    (check-equal? '(#f part) (list left (text)))
    (wait-until left)
    (check-equal? 'whole left)))

(test "with nothing to end, a goodbye ends the server at once"
  (let* ([left #f] [send! (served (lambda () (set! left #t)))])
    (send! (frame (vector 'goodbye)))
    (wait-until left)
    (check-equal? #t left)))

(define (delete-text!) (when (file-exists? file) (delete-file file)))

(define write-ran '(lambda (name input emit) (call-with-output-file name (lambda (p) (write 'ran p)) 'replace)))

;; How the server's one job ended, of a server whose libraries take
;; SECONDS to install.
(define (ending-of worker seconds-left install-seconds)
  (delete-text!)
  (let* ([ended #f] [read-frames (make-frame-reader)]
         [send! (served-with void (lambda (libraries imports) (sleep (make-time 'time-duration 0 install-seconds)))
                  (lambda (bytes)
                    (for-each
                      (lambda (d)
                        (when (eq? 'part (vector-ref d 0))
                          (let ([m (cbor->datum (vector-ref d 4))]) (when (eq? 'end (vector-ref m 0)) (set! ended (vector-ref m 2))))))
                      (read-frames bytes))))])
    (for-each send! (start (make-outgoing) 1 worker (+ (clock-with-sleep) seconds-left)))
    (wait-until ended)
    (list ended (text))))

(test "a command taken in time whose libraries take longer than it has left never runs"
  (check-equal? '(not-done #f) (ending-of write-ran 1 3)))

(test "one that waits for the user's environment longer than it has left never runs"
  (set-user-environment! (lambda () (sleep (make-time 'time-duration 0 2)) '(("A" . "b"))))
  (check-equal? '(not-done #f)
    (ending-of
      '(lambda (name input emit)
         (user-environment)
         (check-in-time! (start-by))
         (call-with-output-file name (lambda (p) (write 'ran p)) 'replace))
      1 0)))

(test "an end from a connection that greeted nobody is answered once no job holds on to anything, though one still writes"
  (delete-text!)
  (let* ([left #f] [m (make-mutex)] [told '()] [s (make-server (lambda () (set! left #t)) clock-with-sleep install-in-memory!)])
    (define (connection! messages)
      (let ([chunks messages])
        (fork-thread
          (lambda ()
            (serve-connection! s
              (lambda ()
                (if (null? chunks)
                    (begin (wait-ms 60000) (eof-object))
                    (let ([chunk (car chunks)]) (set! chunks (cdr chunks)) chunk)))
              (lambda (bytes) (with-mutex m (set! told (append told (list bytes))))) void)))))
    (let* ([o (make-outgoing)]
           [holds (start o 1
                    '(lambda (name input emit receive)
                       (dynamic-wind
                         void
                         (lambda () (receive))
                         (lambda ()
                           (sleep (make-time 'time-duration 300000000 0))
                           (call-with-output-file name (lambda (p) (write 'let-go p)))))))]
           [writes (start o 2
                     '(lambda (name input emit)
                        (sleep (make-time 'time-duration 0 2))
                        (call-with-output-file name (lambda (p) (write 'written p)) 'replace)))])
      (connection! (cons (frame (vector 'hello 1 #f 0)) (append holds writes))))
    (wait-ms 300)
    (set! told '())
    (connection! (list (frame (vector 'end))))
    (wait-until (member (frame (vector 'ended)) told))
    (check-equal? '(let-go #f) (list (text) left))
    (wait-until left)
    (check-equal? 'written (text))))

(test "the frame that ends a server is the one the program sends"
  (check-equal? #vu8(0 0 0 8 #x81 #xd9 1 #x18 #x63 101 110 100) (frame (vector 'end))))
