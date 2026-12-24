(library (remote-server environment)
  (export shell-environment)
  (import (except (chezscheme) process) (process))

  (define mark "the environment Tuna asked for")

  ;; The user's shell may be one that knows little of sh, so sh speaks for
  ;; it, and its start files may print, so the answer has marks.
  (define line (format "exec /bin/sh -c 'echo; echo \"~a\"; env -0; echo \"~a\"'" mark mark))

  (define (index-of text part from)
    (let ([n (string-length part)])
      (let loop ([i from])
        (cond
          [(fx> (fx+ i n) (string-length text)) #f]
          [(string=? part (substring text i (fx+ i n))) i]
          [else (loop (fx+ i 1))]))))

  (define (bindings text)
    (let loop ([from 0] [found '()])
      (let ([end (index-of text "\x0;" from)])
        (if end
            (let* ([binding (substring text from end)] [eq (index-of binding "=" 0)])
              (loop (fx+ end 1)
                (if (and eq (fx> eq 0) (not (string=? "_" (substring binding 0 eq))))
                    (cons (cons (substring binding 0 eq) (substring binding (fx+ eq 1) (string-length binding))) found)
                    found)))
            (reverse found)))))

  (define (answer text)
    (let* ([start (index-of text (string-append "\n" mark "\n") 0)] [from (and start (fx+ start (string-length mark) 2))]
           [end (and from (index-of text mark from))])
      (and end (bindings (substring text from end)))))

  ;; The variables that SHELL, started as for a login and as an interactive
  ;; one, gives a program, as VS Code and Dev Containers ask for them; or
  ;; #f when it gave none within SECONDS. It has a session of its own, so
  ;; that it finds no terminal to wait for.
  (define (shell-environment shell seconds)
    (let* ([p (spawn-process shell (list "-l" "-i" "-c" line)
                (process-options [stdin 'null] [stdout 'pipe] [stderr 'null] [new-session #t]))]
           [mutex (make-mutex)] [told (make-condition)] [text ""] [over? #f]
           [until (add-duration (current-time 'time-utc) (make-time 'time-duration 0 seconds))])
      ;; What the start files leave running may keep the pipe open, so the
      ;; end of the answer is looked for, not the end of the file.
      (fork-thread
        (lambda ()
          (let ([in (process-stdout p)])
            (let loop ()
              (let ([bytes (guard (c [#t (eof-object)]) (get-bytevector-some in))])
                (with-mutex mutex
                  (if (eof-object? bytes)
                      (set! over? #t)
                      (set! text (string-append text (bytevector->string bytes (make-transcoder (latin-1-codec) 'none)))))
                  (condition-broadcast told))
                (if (eof-object? bytes) (close-port in) (loop)))))))
      (let ([found (with-mutex mutex
                     (let wait ()
                       (or (answer text)
                           (and (not over?) (condition-wait told mutex until) (wait)))))])
        (unless found (guard (c [#t (void)]) (process-group-signal! p 'kill)))
        (and found
             (map (lambda (b) (cons (decoded (car b)) (decoded (cdr b)))) found)))))

  ;; Read as Latin 1, since the bytes may come cut within a character.
  (define (decoded text) (utf8->string (string->bytevector text (make-transcoder (latin-1-codec) 'none)))))
