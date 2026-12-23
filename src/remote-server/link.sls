(library (remote-server link)
  (export
    answer-seconds

    frame make-frame-reader

    make-outgoing outgoing-add! outgoing-received! outgoing-after outgoing-empty?

    make-incoming incoming-count incoming-take!)
  (import (chezscheme) (cbor))

  ;; What answers may wait behind, so small enough that a slow line still
  ;; brings one now and then.
  (define part-size 16384)

  ;; How long an end that is given part after part may go without saying so.
  (define answer-seconds 1)

  ;; A part's bytes and the few around them.
  (define longest-frame (fx+ part-size 1024))

  (define (joined a b)
    (let ([v (make-bytevector (fx+ (bytevector-length a) (bytevector-length b)))])
      (bytevector-copy! a 0 v 0 (bytevector-length a))
      (bytevector-copy! b 0 v (bytevector-length a) (bytevector-length b))
      v))

  (define (portion bv start end)
    (let ([v (make-bytevector (fx- end start))])
      (bytevector-copy! bv start v 0 (fx- end start))
      v))

  (define (frame datum)
    (let* ([item (datum->cbor datum)] [length (make-bytevector 4)])
      (bytevector-u32-set! length 0 (bytevector-length item) (endianness big))
      (joined length item)))

  ;; A procedure of the next bytes that returns the data of the frames they
  ;; complete. A length too long is refused before anything is kept for it.
  (define (make-frame-reader)
    (let ([held #vu8()])
      (lambda (bytes)
        (let* ([all (if (fx= 0 (bytevector-length held)) bytes (joined held bytes))] [n (bytevector-length all)])
          (let loop ([at 0] [data '()])
            (let ([size (and (fx>= (fx- n at) 4) (bytevector-u32-ref all at (endianness big)))])
              (when (and size (> size longest-frame))
                (error 'make-frame-reader "a frame too long" size))
              (if (and size (fx>= (fx- n at 4) size))
                  (loop (fx+ at 4 size) (cons (cbor->datum (portion all (fx+ at 4) (fx+ at 4 size))) data))
                  (begin
                    (set! held (portion all at n))
                    (reverse data)))))))))

  ;; One direction's messages, cut into numbered parts and kept until the
  ;; other end has said that it has them, whatever connection took them.
  (define-record-type outgoing
    (sealed #t)
    (fields (mutable last) (mutable kept) (mutable kept-end))
    (protocol (lambda (new) (lambda () (new 0 '() #f)))))

  (define (outgoing-empty? o) (null? (outgoing-kept o)))

  ;; The frames of MESSAGE, for a connection to send.
  (define (outgoing-add! o message)
    (let* ([bytes (datum->cbor message)] [n (bytevector-length bytes)])
      (let loop ([at 0] [frames '()])
        (let* ([end (fxmin n (fx+ at part-size))] [number (+ 1 (outgoing-last o))]
               [f (frame (vector 'part number (fx= end n) (portion bytes at end)))] [cell (list (cons number f))])
          (outgoing-last-set! o number)
          (if (null? (outgoing-kept o)) (outgoing-kept-set! o cell) (set-cdr! (outgoing-kept-end o) cell))
          (outgoing-kept-end-set! o cell)
          (if (fx= end n) (reverse (cons f frames)) (loop end (cons f frames)))))))

  (define (outgoing-after o number)
    (let loop ([kept (outgoing-kept o)])
      (if (and (pair? kept) (<= (caar kept) number)) (loop (cdr kept)) (map cdr kept))))

  (define (outgoing-received! o number)
    (let loop ([kept (outgoing-kept o)])
      (if (and (pair? kept) (<= (caar kept) number)) (loop (cdr kept)) (outgoing-kept-set! o kept))))

  (define-record-type incoming
    (sealed #t)
    (fields (mutable count) (mutable parts))
    (protocol (lambda (new) (lambda () (new 0 '())))))

  ;; The message that this part completes and #t, or #f twice. A part had
  ;; already comes again after a reconnection.
  (define (incoming-take! i number last? bytes)
    (cond
      [(<= number (incoming-count i)) (values #f #f)]
      [(> number (+ 1 (incoming-count i))) (error 'incoming-take! "a part is missing before this one" number)]
      [else
       (incoming-count-set! i number)
       (incoming-parts-set! i (cons bytes (incoming-parts i)))
       (if last?
           (let ([parts (reverse (incoming-parts i))])
             (incoming-parts-set! i '())
             (values (cbor->datum (if (null? (cdr parts)) (car parts) (concatenated parts))) #t))
           (values #f #f))]))

  (define (concatenated parts)
    (let ([all (make-bytevector (fold-left (lambda (n part) (fx+ n (bytevector-length part))) 0 parts))])
      (fold-left
        (lambda (at part)
          (bytevector-copy! part 0 all at (bytevector-length part))
          (fx+ at (bytevector-length part)))
        0 parts)
      all)))
