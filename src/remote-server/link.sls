(library (remote-server link)
  (export
    answer-seconds answer-bytes late-after

    frame make-frame-reader

    make-outgoing outgoing-add! outgoing-next! outgoing-received! outgoing-frames outgoing-empty?
    outgoing-drop! outgoing-in-time outgoing-unwritten
    entry-message entry-asked entry-written?

    make-incoming incoming-count incoming-take! incoming-skip!)
  (import (chezscheme) (cbor))

  ;; What answers may wait behind, so small enough that a slow line still
  ;; brings one now and then.
  (define part-size 16384)

  ;; How long an end that is given part after part may go without saying so.
  (define answer-seconds 1)

  ;; And without saying how far it got, for which the other end waits.
  (define answer-bytes 65536)

  (define late-after 10)

  ;; What may be on its way, so that a key's echo waits behind no more.
  (define window 262144)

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

  (define-record-type queue
    (sealed #t)
    (fields (mutable front) (mutable last))
    (protocol (lambda (new) (lambda () (new '() #f)))))

  (define (enqueue! q v)
    (let ([cell (list v)])
      (if (null? (queue-front q)) (queue-front-set! q cell) (set-cdr! (queue-last q) cell))
      (queue-last-set! q cell)))

  (define (dequeue! q)
    (let ([v (car (queue-front q))])
      (queue-front-set! q (cdr (queue-front q)))
      v))

  (define (queue-replace! q items)
    (queue-front-set! q '())
    (for-each (lambda (v) (enqueue! q v)) items))

  (define (queue-empty? q) (null? (queue-front q)))

  ;; One direction's messages, cut into parts. A part gets its number as it
  ;; is first written, and is kept until the other end has said that it has
  ;; it, whatever connection took it. The messages that must not come late
  ;; go first, in their order. The others take turns by the part, a lane
  ;; for each job, so that a large file holds up no other.
  (define-record-type outgoing
    (sealed #t)
    (fields (mutable last) kept urgent (mutable lanes) (mutable unanswered))
    (protocol (lambda (new) (lambda () (new 0 (make-queue) (make-queue) '() 0)))))

  (define-record-type lane
    (sealed #t)
    (fields id entries))

  ;; One without bytes says that the part of its number was taken back.
  (define-record-type entry
    (sealed #t)
    (fields (mutable number) lane message asked first? last? bytes))

  (define (entry-written? e) (and (entry-number e) #t))

  (define (entry-size e) (if (entry-bytes e) (bytevector-length (entry-bytes e)) 0))

  (define (outgoing-empty? o)
    (and (queue-empty? (outgoing-kept o)) (queue-empty? (outgoing-urgent o)) (null? (outgoing-lanes o))))

  ;; DEADLINE tells of the time a message was asked for the latest it may
  ;; be taken, by the other end's clock, which is known only as it is
  ;; written.
  (define (entry->frame e deadline)
    (frame
      (if (entry-bytes e)
          (vector 'part (entry-number e) (entry-lane e) (entry-last? e) (entry-bytes e)
            (and (entry-asked e) (deadline (entry-asked e))))
          (vector 'skip (entry-number e) (entry-lane e)))))

  ;; ASKED is when the user asked for MESSAGE, which must not come late,
  ;; or #f.
  (define (outgoing-add! o message asked)
    (let* ([bytes (datum->cbor message)] [n (bytevector-length bytes)] [id (if asked 'in-time (vector-ref message 1))]
           [entries (if asked
                        (outgoing-urgent o)
                        (lane-entries
                          (or (find (lambda (l) (eqv? id (lane-id l))) (outgoing-lanes o))
                              (let ([l (make-lane id (make-queue))])
                                (outgoing-lanes-set! o (append (outgoing-lanes o) (list l)))
                                l))))])
      (let loop ([at 0])
        (let ([end (fxmin n (fx+ at part-size))])
          (enqueue! entries (make-entry #f id message asked (fx= at 0) (fx= end n) (portion bytes at end)))
          (unless (fx= end n) (loop end))))))

  (define (write! o e deadline)
    (outgoing-last-set! o (+ 1 (outgoing-last o)))
    (entry-number-set! e (outgoing-last o))
    (outgoing-unanswered-set! o (fx+ (outgoing-unanswered o) (entry-size e)))
    (enqueue! (outgoing-kept o) e)
    (entry->frame e deadline))

  ;; The next frame to write, or #f while there is none or enough is on
  ;; its way.
  (define (outgoing-next! o deadline)
    (cond
      [(not (queue-empty? (outgoing-urgent o))) (write! o (dequeue! (outgoing-urgent o)) deadline)]
      [(or (null? (outgoing-lanes o)) (fx>= (outgoing-unanswered o) window)) #f]
      [else
       (let* ([l (car (outgoing-lanes o))] [e (dequeue! (lane-entries l))] [others (cdr (outgoing-lanes o))])
         (outgoing-lanes-set! o (if (queue-empty? (lane-entries l)) others (append others (list l))))
         (write! o e deadline))]))

  ;; After a reconnection, what was written and not received.
  (define (outgoing-frames o deadline) (map (lambda (e) (entry->frame e deadline)) (queue-front (outgoing-kept o))))

  ;; The entries that must not come late and that the other end has not
  ;; said it has.
  (define (outgoing-in-time o) (append (filter entry-asked (queue-front (outgoing-kept o))) (queue-front (outgoing-urgent o))))

  ;; The messages that no connection has taken a part of.
  (define (outgoing-unwritten o)
    (map entry-message
      (filter entry-first?
        (append (queue-front (outgoing-urgent o))
          (apply append (map (lambda (l) (queue-front (lane-entries l))) (outgoing-lanes o)))))))

  ;; Takes back the messages with a time that DROP? holds of and returns
  ;; them. What was written has its number, so a frame that says so goes in
  ;; its place.
  (define (outgoing-drop! o drop?)
    (let ([dropped (filter drop? (outgoing-in-time o))])
      (queue-replace! (outgoing-kept o)
        (map (lambda (e) (if (memq e dropped) (make-entry (entry-number e) (entry-lane e) #f #f #f #t #f) e))
             (queue-front (outgoing-kept o))))
      (queue-replace! (outgoing-urgent o) (remp (lambda (e) (memq e dropped)) (queue-front (outgoing-urgent o))))
      (map entry-message (filter entry-last? dropped))))

  (define (outgoing-received! o number)
    (let loop ()
      (unless (queue-empty? (outgoing-kept o))
        (let ([e (car (queue-front (outgoing-kept o)))])
          (when (<= (entry-number e) number)
            (dequeue! (outgoing-kept o))
            (outgoing-unanswered-set! o (fxmax 0 (fx- (outgoing-unanswered o) (entry-size e))))
            (loop))))))

  (define-record-type incoming
    (sealed #t)
    (fields (mutable count) lanes)
    (protocol (lambda (new) (lambda () (new 0 (make-hashtable equal-hash equal?))))))

  ;; The bytes of the message that this part completes, or #f. A part had
  ;; already comes again after a reconnection.
  (define (incoming-take! i number lane last? bytes)
    (cond
      [(<= number (incoming-count i)) #f]
      [(> number (+ 1 (incoming-count i))) (error 'incoming-take! "a part is missing before this one" number)]
      [else
       (incoming-count-set! i number)
       (let ([parts (cons bytes (hashtable-ref (incoming-lanes i) lane '()))])
         (cond
           [last?
            (hashtable-delete! (incoming-lanes i) lane)
            (if (null? (cdr parts)) (car parts) (concatenated (reverse parts)))]
           [else (hashtable-set! (incoming-lanes i) lane parts) #f]))]))

  (define (incoming-skip! i number lane)
    (when (> number (incoming-count i))
      (incoming-count-set! i number)
      (hashtable-delete! (incoming-lanes i) lane)))

  (define (concatenated parts)
    (let ([all (make-bytevector (fold-left (lambda (n part) (fx+ n (bytevector-length part))) 0 parts))])
      (fold-left
        (lambda (at part)
          (bytevector-copy! part 0 all at (bytevector-length part))
          (fx+ at (bytevector-length part)))
        0 parts)
      all)))
