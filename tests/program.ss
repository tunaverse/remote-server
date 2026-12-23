;; Asks the program itself for a job, through its input and output as a
;; login does. A C procedure missing from its table shows only here.
(import (chezscheme) (remote-server calling) (remote-server link))

(define program (cadr (command-line)))
(define id (format "~(~x~)" (+ (get-process-id) (* 1000000 (time-second (current-time))))))

(define-values (to from errors pid)
  (open-process-ports (format "exec '~a' connect ~a" program id) (buffer-mode block)))

(define (read-line)
  (let loop ([bytes '()])
    (let ([b (get-u8 from)])
      (cond
        [(eof-object? b) (error 'program "ended before it was ready" (utf8->string (u8-list->bytevector (reverse bytes))))]
        [(fx= b 10) (utf8->string (u8-list->bytevector (reverse bytes)))]
        [else (loop (cons b bytes))]))))

(unless (string=? "ready" (read-line))
  (error 'program "is not ready"))

(define caller (make-caller))
(define results '())

(define (act! actions)
  (for-each
    (lambda (action)
      (case (car action)
        [(write) (put-bytevector to (cdr action)) (flush-output-port to)]
        [(message) (set! results (cons (cdr action) results))]))
    actions))

(caller-say! caller 0 (vector 'start 1 '() '((chezscheme) (host) (cbor))
                        '(lambda (name input emit) (emit (list (host-real-path name) (cbor->datum (datum->cbor input)))))
                        "/usr/.." '#(1 "é" symbol)))
(act! (caller-connected! caller 0))
(let loop ()
  (unless (exists (lambda (m) (eq? 'end (vector-ref m 0))) results)
    (let ([bytes (get-bytevector-some from)])
      (when (eof-object? bytes) (error 'program "ended during the job"))
      (act! (caller-heard! caller 0 bytes))
      (loop))))

(unless (equal? results '(#(end 1 #f) #(result 1 ("/" #(1 "é" symbol)))))
  (error 'program "gave another answer" results))
(act! (list (cons 'write (frame (vector 'goodbye)))))
