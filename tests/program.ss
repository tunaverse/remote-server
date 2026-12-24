;; Asks the program itself for jobs, through its input and output as a login
;; does. A C procedure missing from its table shows only here.
(import (chezscheme) (test) (remote-server calling) (remote-server link) (remote-server job))

(define (shell line)
  (let-values ([(to from errors pid) (open-process-ports line (buffer-mode block) (native-transcoder))])
    (let ([text (get-string-all from)])
      (close-port to) (close-port from) (close-port errors)
      (if (eof-object? text) "" (substring text 0 (- (string-length text) 1))))))

(define home (shell "mktemp -d /tmp/tuna-server-test-XXXXXX"))
(define cache (string-append home "/.cache/tuna-remote-server"))
(define built (cadr (command-line)))
(define program (string-append cache "/" (shell (format "sha256sum < '~a' | cut -c1-64" built))))
(shell (format "mkdir -p '~a' && cp '~a' '~a'; echo" cache built program))

(define last-id 0)
(define (new-id)
  (set! last-id (+ last-id 1))
  (format "~(~x~)" (+ last-id (* 1000 (+ (get-process-id) (* 1000000 (time-second (current-time))))))))

(define (socket-of id) (format "/tmp/tuna-~a/~a.socket" (shell "id -u") id))

(define-record-type login (fields id to from pid caller (mutable messages)))

(define (read-line from)
  (let loop ([bytes '()])
    (let ([b (get-u8 from)])
      (cond
        [(or (eof-object? b) (fx= b 10)) (utf8->string (u8-list->bytevector (reverse bytes)))]
        [else (loop (cons b bytes))]))))

(define (act! l actions)
  (for-each
    (lambda (action)
      (case (car action)
        [(write) (put-bytevector (login-to l) (cdr action)) (flush-output-port (login-to l))]
        [(message) (login-messages-set! l (append (login-messages l) (list (cdr action))))]))
    actions))

;; BEFORE is what the login's shell does first.
(define log-in
  (case-lambda
    [(id) (log-in id ":")]
    [(id before)
     (let-values ([(to from errors pid)
                   (open-process-ports (format "export HOME='~a' SHELL='~a/shell'; ~a; exec '~a' connect ~a" home home before program id) (buffer-mode block))])
       (unless (string=? "ready" (read-line from)) (error 'program "is not ready"))
       (let ([l (make-login id to from pid (make-caller) '())])
         (caller-say! (login-caller l) (clock-with-sleep) (start 1 '() '((chezscheme)) '(lambda (name input emit) (emit #t)) #f) #f)
         (act! l (caller-connected! (login-caller l) (clock-with-sleep)))
         (ending-of l 1)
         l))]))

(define (start n libraries imports source input) (vector 'start n libraries imports source home input))

(define (say! l message asked) (act! l (caller-say! (login-caller l) (clock-with-sleep) message asked)))

(define (hear! l)
  (let ([bytes (get-bytevector-some (login-from l))])
    (when (eof-object? bytes) (error 'program "ended"))
    (act! l (caller-heard! (login-caller l) (clock-with-sleep) bytes))))

(define (told l kind n)
  (map (lambda (m) (vector-ref m 2)) (filter (lambda (m) (and (eq? kind (vector-ref m 0)) (eqv? n (vector-ref m 1)))) (login-messages l))))

(define (ending-of l n)
  (let ([ended (told l 'end n)]) (if (null? ended) (begin (hear! l) (ending-of l n)) (car ended))))

(define (leave! l) (act! l (list (cons 'write (frame (vector 'goodbye))))))

(define (write-shell! text)
  (call-with-output-file (string-append home "/shell") (lambda (p) (put-string p text)) 'replace)
  (chmod (string-append home "/shell") #o755))

;; Prints as start files may, and leaves a program that holds its output.
(write-shell! "#!/bin/sh\necho hello from a start file\nsleep 5 &\nexport FROM_START_FILES='two\nlines' LOGIN_ARGUMENTS=\"$1 $2\"\nshift 2\nexec /bin/sh \"$@\"\n")

(define run-command
  '(lambda (name line emit)
     (let ([environment (user-environment)])
       (check-in-time! (start-by))
       (let ([r (run-process "/bin/sh" (list "-c" line) #f (process-options [environment environment]))])
         (emit (cons (exit-status-code (process-result-status r)) (utf8->string (process-result-stdout r))))))))

(define run-imports '((except (chezscheme) process) (process) (remote-server job)))

(define library-a '(library (try a) (export a) (import (chezscheme)) (define a "é from a")))
(define library-b '(library (try b) (export b) (import (chezscheme) (prefix (try a) a:)) (define b (string-append a:a " by b"))))

(define (libraries) (let ([folder (string-append program ".libraries")]) (if (file-directory? folder) (list-sort string<? (directory-list folder)) '())))

(define one (log-in (new-id)))

(test "a job uses the program's libraries, and a program has what the user's start files give"
  (say! one (start 2 '() '((chezscheme) (host) (cbor)) '(lambda (name input emit) (emit (list (host-real-path "/usr/..") (cbor->datum (datum->cbor input))))) '#(1 "é" symbol)) #f)
  (check-equal? #f (ending-of one 2))
  (check-equal? '(("/" #(1 "é" symbol))) (told one 'result 2))
  (say! one (start 3 '() run-imports run-command "echo \"$FROM_START_FILES, $LOGIN_ARGUMENTS\"; exit 3") (clock-with-sleep))
  (check-equal? #f (ending-of one 3))
  (check-equal? '((3 . "two\nlines, -l -i\n")) (told one 'result 3))
  (check-equal? '() (told one 'notice 0)))

(define use-b '(lambda (name input emit) (emit b)))

(test "libraries that two servers get at once are compiled whole, and a script finds them as a holder does"
  (let ([two (log-in (new-id))] [three (log-in (new-id))])
    (for-each (lambda (l) (say! l (start 4 (list library-a library-b) '((chezscheme) (try b)) use-b #f) #f)) (list two three))
    (for-each
      (lambda (l)
        (check-equal? #f (ending-of l 4))
        (check-equal? '("é from a by b") (told l 'result 4)))
      (list two three))
    (check-equal? 2 (length (libraries)))
    (call-with-output-file (string-append home "/script.ss")
      (lambda (p)
        (for-each (lambda (form) (write form p))
          `((library-directories ',(map (lambda (name) (let ([f (string-append program ".libraries/" name)]) (cons f f))) (libraries)))
            (import (try b) (only (process) process?))
            (display (list b (command-line-arguments))))))
      'replace)
    (check-equal? "(é from a by b (x y))" (shell (format "~a --script ~a/script.ss x y; echo" program home)))
    (let ([before (libraries)])
      (say! one (start 4 (list library-a library-b) '((chezscheme) (try b)) use-b #f) #f)
      (check-equal? #f (ending-of one 4))
      (check-equal? '("é from a by b") (told one 'result 4))
      (check-equal? before (libraries)))
    (leave! two)
    (leave! three)))

(test "a library that cannot be kept fails its job, leaves nothing behind, and is there once it can"
  (let ([library-c '(library (try c) (export c) (import (chezscheme)) (define c 'c))] [before (libraries)]
        [use-c '(lambda (name input emit) (emit c))])
    (say! one (start 5 '() run-imports run-command (format "chmod 500 '~a.libraries'" program)) (clock-with-sleep))
    (ending-of one 5)
    (say! one (start 6 (list library-c) '((chezscheme) (try c)) use-c #f) #f)
    (check-equal? 'raised (vector-ref (ending-of one 6) 0))
    (check-equal? before (libraries))
    (say! one (start 7 '() run-imports run-command (format "chmod 700 '~a.libraries'" program)) (clock-with-sleep))
    (ending-of one 7)
    (say! one (start 8 '() '((chezscheme) (try c)) use-c #f) #f)
    (check-equal? #f (ending-of one 8))
    (check-equal? '(c) (told one 'result 8))))

(test "end ends servers of other runs, and one that is stopped only when it is told to"
  (let ([two (log-in (new-id))] [three (log-in (new-id))])
    (define (server-pid l) (shell (format "ps -eo pid,sid,args | grep '[ ]connect ~a' | awk '$1 == $2 {print $1}'" (login-id l))))
    (check-equal? "" (shell (format "~a end abcdef ~a; echo" program (login-id two))))
    (check-equal? #f (file-exists? (socket-of (login-id two))))
    (shell (format "kill -STOP ~a; echo" (server-pid three)))
    (check-equal? (format "stuck ~a\nstays ~a" (login-id three) (login-id three)) (shell (format "echo no | ~a end ~a" program (login-id three))))
    (check-equal? #t (file-exists? (socket-of (login-id three))))
    (check-equal? (format "stuck ~a\nended ~a" (login-id three) (login-id three)) (shell (format "echo end | ~a end ~a" program (login-id three))))
    (check-equal? "" (server-pid three))
    (check-equal? "" (shell (format "~a end ~a; echo" program (login-id three))))
    (check-equal? #f (file-exists? (socket-of (login-id three))))))

(test "what nothing used for thirty days goes, and nothing else"
  (define (make! name age) (shell (format "cd '~a' && mkdir -p ~a && touch -d '~a days ago' ~a; echo" cache name age name)))
  (define old (make-string 64 #\a)) (define new (make-string 64 #\b))
  (make! old 31)
  (make! (string-append old ".libraries") 31)
  (make! new 29)
  (make! (string-append new ".libraries") 31)
  (make! "notes" 31)
  (make! (string-append (path-last program) ".libraries/unused") 31)
  (let ([two (log-in (new-id))])
    (let wait ([n 0])
      (when (and (< n 100) (file-exists? (string-append program ".libraries/unused")))
        (sleep (make-time 'time-duration 20000000 0))
        (wait (+ n 1))))
    (check-equal? (list-sort string<? (list new (string-append new ".libraries") "notes" (path-last program) (string-append (path-last program) ".libraries")))
      (list-sort string<? (directory-list cache)))
    (check-equal? 3 (length (libraries)))
    (leave! two)))

(test "start files that never end are given 10 seconds, the user is told, and programs run without them"
  (write-shell! "#!/bin/sh\nsleep 1000\n")
  (let ([two (log-in (new-id))])
    (say! two (start 2 '() run-imports run-command "true") (- (clock-with-sleep) 1))
    (check-equal? 'not-done (ending-of two 2))
    (check-equal? 1 (length (told two 'notice 0)))
    (say! two (start 3 '() run-imports run-command "echo \"$HOME\"") (clock-with-sleep))
    (check-equal? #f (ending-of two 3))
    (check-equal? (list (cons 0 (string-append home "\n"))) (told two 'result 3))
    (leave! two)))

(leave! one)
(shell (format "rm -rf '~a'; echo" home))
