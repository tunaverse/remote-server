(import (chezscheme) (test) (remote-server serving) (remote-server link))

(define (pause ms) (sleep (make-time 'time-duration (* ms 1000000) 0)))

(define-syntax wait-until
  (syntax-rules () [(_ e) (let loop ([n 0]) (unless (or e (= n 500)) (pause 10) (loop (+ n 1))))]))

;; A server that is sent MESSAGES as they are given.
(define (served left!)
  (define m (make-mutex)) (define changed (make-condition)) (define chunks '())
  (define s (make-server left!))
  (define (receive)
    (with-mutex m
      (let next ()
        (if (null? chunks)
            (begin (condition-wait changed m) (next))
            (let ([chunk (car chunks)]) (set! chunks (cdr chunks)) chunk)))))
  (define (send! bytes) (with-mutex m (set! chunks (append chunks (list bytes))) (condition-broadcast changed)))
  (fork-thread (lambda () (serve-connection! s receive void void)))
  (send! (frame (vector 'hello 1 #f 0)))
  send!)

(define file "build/leaving")

(define (text) (if (file-exists? file) (call-with-input-file file read) #f))

(define (start o number worker) (outgoing-add! o (vector 'start number '() '((chezscheme)) worker file #f)))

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
    (pause 100)
    (check-equal? '(#f part) (list left (text)))
    (wait-until left)
    (check-equal? 'whole left)))

(test "with nothing to end, a goodbye ends the server at once"
  (let* ([left #f] [send! (served (lambda () (set! left #t)))])
    (send! (frame (vector 'goodbye)))
    (wait-until left)
    (check-equal? #t left)))
