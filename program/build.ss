;;; Compiles the server's libraries and joins them in one boot file.
(define objects "/build/objects")
(library-directories
  (map (lambda (source) (cons source (string-append objects source)))
       '("/source/src" "/libraries/chez-cbor/src" "/libraries/chez-net/src" "/libraries/chez-host/src" "/libraries/chez-process/src")))
(compile-imported-libraries #t)
(compile-file-message #f)
(optimize-level 2)
(generate-inspector-information #f)

;; The last ones are here for the jobs, whose own libraries import them.
(define wanted '((remote-server main) (host) (cbor) (net) (net unix) (process) (remote-server job)))

(define ordered
  (let loop ([left wanted] [done '()])
    (cond
      [(null? left) done]
      [(member (car left) done) (loop (cdr left) done)]
      [else
       (environment (car left))
       (invoke-library (car left))
       (let ([done (loop (library-requirements (car left)) done)])
         (loop (cdr left) (if (library-object-filename (car left)) (append done (list (car left))) done)))])))

;; Libraries that start threads fail now and then when they are loaded
;; from a boot file, so the server's start as the program does.
(call-with-output-file "/build/start.ss"
  (lambda (p)
    (for-each (lambda (form) (write form p) (newline p))
      '((import (chezscheme))
        (suppress-greeting #t)
        (scheme-start
          (lambda (what . arguments)
            (if (string=? what "--script")
                (let ([leave (exit-handler)])
                  ;; Chez's own handler leaves what the script printed in
                  ;; the port.
                  (exit-handler
                    (lambda status
                      (flush-output-port (console-output-port))
                      (flush-output-port (console-error-port))
                      (apply leave status)))
                  (command-line-arguments (cdr arguments))
                  (load (car arguments))
                  (exit 0))
                (begin
                  (command-line arguments)
                  ;; All it needs is in the program.
                  (library-directories '())
                  (apply (eval 'serve-forever (environment '(remote-server main))) arguments))))))))
  'replace)
(compile-file "/build/start.ss" "/build/start.so")
(apply make-boot-file "/build/server.boot" '("scheme" "petite")
  (append (map library-object-filename ordered) '("/build/start.so")))
