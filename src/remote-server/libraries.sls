(library (remote-server libraries)
  (export make-library-installer libraries-of clean-old! mark-used!)
  (import (except (chezscheme) process) (only (process) run-process process-options process-result-status process-result-stdout exit-status-code)
          (only (host) host-set-modified-time!))

  ;; A holder is a process of its own and needs the libraries of the job
  ;; that starts it, so they are kept as files. Each is in a folder named by
  ;; what it and the libraries it imports say. A process apart compiles
  ;; them, against the files alone: two servers that compiled one library
  ;; each would have two of it, and what the one compiled next would not
  ;; load with the other's.
  (define (compiling-script)
    '((define what (call-with-input-file (car (command-line-arguments)) read))
      (define folder (path-parent (car (command-line-arguments))))
      (compile-file-message #f)
      (generate-inspector-information #f)
      (optimize-level 2)
      (define (make-folders path)
        (unless (file-directory? path)
          (make-folders (path-parent path))
          (mkdir path #o700)))
      (guard (c [#t (display-condition c) (exit 1)])
        (for-each
          (lambda (library number)
            (let-values ([(target file form directories) (apply values library)])
              (let* ([new (format "~a/~a" folder number)] [source (format "~a/~a" new file)])
                (make-folders (path-parent source))
                (call-with-output-file source (lambda (p) (write form p)))
                (library-directories directories)
                (compile-library source (string-append (path-root source) ".so"))
                ;; Another server may have been first.
                (guard (c [(file-directory? target) (exit 3)]) (rename-file new target)))))
          what (iota (length what))))))

  (define (name-of form) (let ([name (cadr form)]) (if (list? (car (reverse name))) (reverse (cdr (reverse name))) name)))

  (define (file-of name)
    (string-append
      (fold-left (lambda (path part) (string-append path "/" (symbol->string part))) (symbol->string (car name)) (cdr name))
      ".sls"))

  ;; Two sums of 37 bits, since nobody chooses what is hashed here to
  ;; collide.
  (define (hash text)
    (let ([bytes (string->utf8 text)] [mask #x1FFFFFFFFF])
      (let loop ([i 0] [a 7] [b 11])
        (if (fx= i (bytevector-length bytes))
            (format "~(~x-~x~)" a b)
            (let ([byte (bytevector-u8-ref bytes i)])
              (loop (fx+ i 1) (fxand mask (fx+ (fx* a 1000003) byte)) (fxand mask (fx+ (fx* b 4000037) byte 1))))))))

  (define (import-specs form)
    (apply append (map cdr (filter (lambda (part) (and (pair? part) (eq? (car part) 'import))) (cddr form)))))

  (define (library-of spec)
    (if (and (pair? (cdr spec)) (memq (car spec) '(only except prefix rename add-prefix drop-prefix alias for library)))
        (library-of (cadr spec))
        spec))

  (define (delete-tree path)
    (guard (c [#t (void)])
      (cond
        [(file-directory? path #f)
         (for-each (lambda (name) (delete-tree (string-append path "/" name))) (directory-list path))
         (delete-directory path)]
        [else (delete-file path)])))

  (define (random-name) (format "new-~a-~a" (get-process-id) (time-nanosecond (current-time))))

  (define (make-folder path)
    (unless (file-directory? path)
      (make-folder (path-parent path))
      (guard (c [(file-directory? path) (void)]) (mkdir path #o700))))

  ;; Returns a procedure of a list of forms, libraries each after those it
  ;; imports, and of a job's import specs, that makes what the specs name
  ;; ones that this process can import, and a holder it starts. FOLDER is
  ;; where they are kept and PROGRAM runs a script with --script. Returns
  ;; too a procedure that tells the folders of those it made so, on any
  ;; thread: library-directories is each thread's own.
  (define (make-library-installer folder program)
    (define-record-type library
      (sealed #t)
      (fields form folder below (mutable installed?))) ; BELOW is the folders of what it imports
    (define libraries (make-hashtable equal-hash equal?))
    (define own-directories (library-directories))
    (define installed '())
    (define (directories folders) (append (map (lambda (folder) (cons folder folder)) folders) own-directories))
    (define (known specs) (filter values (map (lambda (spec) (hashtable-ref libraries (library-of spec) #f)) specs)))
    (define (union lists) (fold-left (lambda (all items) (append all (remp (lambda (item) (member item all)) items))) '() lists))
    (define (add! form)
      (let ([below (union (map (lambda (l) (cons (library-folder l) (library-below l))) (known (import-specs form))))])
        (hashtable-set! libraries (name-of form)
          (make-library form (string-append folder "/" (hash (format "~s ~s" form (map path-last (list-sort string<? below))))) below #f))))
    ;; Each after those it imports.
    (define (needed specs)
      (union (map (lambda (l) (append (needed (import-specs (library-form l))) (list l))) (known specs))))
    (define (compile! libraries)
      (let ([work (string-append folder "/" (random-name))])
        (make-folder work)
        (dynamic-wind
          void
          (lambda ()
            (call-with-output-file (string-append work "/script.ss")
              (lambda (p) (for-each (lambda (form) (write form p) (newline p)) (compiling-script))))
            (call-with-output-file (string-append work "/what.ss")
              (lambda (p)
                (write
                  (map (lambda (l) (list (library-folder l) (file-of (name-of (library-form l))) (library-form l) (directories (library-below l)))) libraries)
                  p)))
            (let* ([result (run-process program (list "--script" (string-append work "/script.ss") (string-append work "/what.ss")) #f
                             (process-options [stderr 'stdout]))]
                   [code (exit-status-code (process-result-status result))])
              (unless (memv code '(0 3))
                (error 'install-libraries "cannot compile what the job came with" (utf8->string (process-result-stdout result))))))
          (lambda () (delete-tree work)))))
    (define (install! forms specs)
      (for-each add! forms)
      ;; Those of a job that failed, as on a full disk, are not sent again.
      (let ([wanted (remp library-installed? (needed specs))])
        (let again ()
          (let ([missing (remp (lambda (l) (file-directory? (library-folder l))) wanted)])
            (unless (null? missing)
              (compile! missing)
              (again))))
        (compile-imported-libraries #f)
        (for-each
          (lambda (l)
            (mark-used! (library-folder l))
            (library-directories (cons (cons (library-folder l) (library-folder l)) (library-directories)))
            (set! installed (cons (library-folder l) installed))
            (library-installed?-set! l #t))
          wanted)))
    (values install! (lambda () installed)))

  (define (mark-used! path)
    (guard (c [#t (void)]) (host-set-modified-time! path (time-second (current-time 'time-utc)))))

  (define thirty-days (* 30 24 60 60))

  (define (old? path)
    (guard (c [#t #f])
      (> (- (time-second (current-time 'time-utc)) (time-second (file-modification-time path))) thirty-days)))

  ;; Deletes what nothing used for thirty days: the programs beside PROGRAM,
  ;; each with its libraries, and libraries of PROGRAM's own. A program's
  ;; name is its hash, and what belongs to it starts with that.
  (define (clean-old! program)
    (define cache (path-parent program))
    (define own (path-last program))
    (define (program-of name)
      (and (fx>= (string-length name) 64) (hash? (substring name 0 64)) (substring name 0 64)))
    (define (delete-old! folder keep? judged-by)
      (guard (c [#t (void)])
        (for-each
          (lambda (name)
            (unless (or (keep? name) (not (old? (judged-by name))))
              (delete-tree (string-append folder "/" name))))
          (directory-list folder))))
    (define (in folder) (lambda (name) (string-append folder "/" name)))
    (delete-old! cache (lambda (name) (let ([program (program-of name)]) (or (not program) (string=? own program))))
      (lambda (name) (let ([program (string-append cache "/" (program-of name))]) (if (file-exists? program) program (string-append cache "/" name)))))
    (delete-old! (libraries-of program) (lambda (name) #f) (in (libraries-of program))))

  (define (hash? text) (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) (string->list text)))

  (define (libraries-of program) (string-append program ".libraries")))
