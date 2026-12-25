(library (remote-server link)
  (export
    late-after

    frame make-frame-reader

    make-outgoing outgoing-add! outgoing-next! outgoing-received! outgoing-again! outgoing-empty?
    outgoing-drop! outgoing-in-time outgoing-unwritten
    entry-message entry-asked entry-lone? entry-last? entry-written?

    make-incoming incoming-count incoming-take! incoming-skip!

    answers-each-part make-answers answers-part! answers-at-once! answers-due answers-given!)
  (import (chezscheme) (cbor))

  ;; What answers may wait behind, so small enough that a slow line still
  ;; brings one now and then.
  (define part-size 16384)

  (define late-after 10)

  ;; What may be on its way is what the line carries in its shortest trip,
  ;; without which it would stand idle, and in this long, which is how long
  ;; a key's echo waits behind the rest.
  (define seconds-ahead .1)

  (define most-ahead 1048576)

  ;; Before anything is known of the line, and once what is known is old.
  (define first-ahead 65536)

  ;; How long a measure of the line holds.
  (define measure-seconds 10)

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

  ;; What the answers on one connection tell of its line: the bytes that
  ;; arrived, the shortest trip of a part and its answer, and how much may
  ;; be on its way, each with the time it was measured. QUEUED is the last
  ;; number that may have waited behind a transfer, while the trip is
  ;; measured anew.
  (define-record-type line
    (sealed #t)
    (fields (mutable arrived) (mutable trip) (mutable trip-at) (mutable queued) (mutable ahead) (mutable ahead-at))
    (protocol (lambda (new) (lambda () (new 0 #f 0 #f first-ahead 0)))))

  ;; One direction's messages, cut into parts. A part gets its number as it
  ;; is written, and is kept until the other end has said that it has it.
  ;; The messages that must not come late go first, in their order. The
  ;; others take turns by the part, a lane for each job, so that a large
  ;; file holds up no other.
  (define-record-type outgoing
    (sealed #t)
    (fields (mutable last) kept urgent (mutable lanes) (mutable unanswered) (mutable line) (mutable answers-each-part?))
    (protocol (lambda (new) (lambda () (new 0 (make-queue) (make-queue) '() 0 (make-line) #t)))))

  (define-record-type lane
    (sealed #t)
    (fields id entries))

  ;; WRITTEN is when the part was written, ARRIVED what had arrived by
  ;; then, and MORE? whether another part waited, without which the time it
  ;; took says little of how much the line carries. One whose bytes are #f
  ;; was taken back, and says so to the other end.
  (define-record-type entry
    (sealed #t)
    (fields (mutable number) lane message asked lone? first? last? size (mutable bytes) (mutable written) (mutable arrived) (mutable more?))
    (protocol
      (lambda (new)
        (lambda (lane message asked lone? first? last? bytes)
          (new #f lane message asked lone? first? last? (bytevector-length bytes) bytes #f #f #f)))))

  (define (entry-written? e) (and (entry-number e) #t))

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

  ;; A new lane has the next turn, so that a key's echo waits behind no
  ;; large file. A job with more to say than the line carries keeps its
  ;; lane, and so takes nobody's turn.
  (define (lane-of! o id)
    (or (find (lambda (l) (eqv? id (lane-id l))) (outgoing-lanes o))
        (let ([l (make-lane id (make-queue))])
          (outgoing-lanes-set! o (cons l (outgoing-lanes o)))
          l)))

  ;; ASKED is when the user asked for MESSAGE, which must not come late,
  ;; or #f. The loss of one that is LONE? changes nothing for others.
  (define (outgoing-add! o message asked lone?)
    (let* ([bytes (datum->cbor message)] [n (bytevector-length bytes)] [id (if asked 'in-time (vector-ref message 1))]
           [entries (if asked (outgoing-urgent o) (lane-entries (lane-of! o id)))])
      (let loop ([at 0])
        (let ([end (fxmin n (fx+ at part-size))])
          (enqueue! entries (make-entry id message asked lone? (fx= at 0) (fx= end n) (portion bytes at end)))
          (unless (fx= end n) (loop end))))))

  (define (write! o e now deadline)
    (outgoing-last-set! o (+ 1 (outgoing-last o)))
    (entry-number-set! e (outgoing-last o))
    (entry-written-set! e now)
    (entry-arrived-set! e (line-arrived (outgoing-line o)))
    (entry-more?-set! e (pair? (outgoing-lanes o)))
    (outgoing-unanswered-set! o (fx+ (outgoing-unanswered o) (entry-size e)))
    (enqueue! (outgoing-kept o) e)
    (entry->frame e deadline))

  ;; While the queue on the line is never empty no trip is the shortest, so
  ;; now and then nothing is written until all that may have queued has
  ;; arrived. Keys go on meanwhile and may never pause, and those written
  ;; once the transfer is through met no queue, so they are not waited for.
  (define (room? o now)
    (let ([l (outgoing-line o)] [on-its-way (outgoing-unanswered o)] [kept (queue-front (outgoing-kept o))])
      (define (old? at) (> now (+ at measure-seconds)))
      (when (old? (line-ahead-at l)) (line-ahead-set! l (fxmin first-ahead (line-ahead l))))
      (cond
        [(not (old? (line-trip-at l))) (line-queued-set! l #f)]
        [(and (not (line-queued l)) (for-all entry-asked kept)) (line-queued-set! l (outgoing-last o))])
      (when (and (line-queued l) (or (null? kept) (> (entry-number (car kept)) (line-queued l)))) (line-trip-set! l #f))
      (if (outgoing-answers-each-part? o)
          (and (fx< on-its-way (line-ahead l)) (not (and (line-trip l) (old? (line-trip-at l)))))
          ;; An older end answers only each 64 KB, which is too seldom to
          ;; measure by, and less would never bring an answer.
          (fx< on-its-way 262144))))

  ;; The next frame to write, or #f while there is none or enough is on
  ;; its way.
  (define (outgoing-next! o now deadline)
    (cond
      [(not (queue-empty? (outgoing-urgent o))) (write! o (dequeue! (outgoing-urgent o)) now deadline)]
      [(or (null? (outgoing-lanes o)) (not (room? o now))) #f]
      [else
       (let* ([l (car (outgoing-lanes o))] [e (dequeue! (lane-entries l))] [others (cdr (outgoing-lanes o))])
         (outgoing-lanes-set! o (if (queue-empty? (lane-entries l)) others (append others (list l))))
         (write! o e now deadline))]))

  ;; On a new connection, whose other end has all up to NUMBER: what it has
  ;; not is as if never written, since the line before may have been
  ;; another, and a key need not wait behind all that was on its way there.
  (define (outgoing-again! o number answers-each-part?)
    (outgoing-received! o number #f)
    (let-values ([(urgent others) (partition entry-asked (queue-front (outgoing-kept o)))])
      (define (put-back! queue entries) (queue-replace! queue (append entries (queue-front queue))))
      (for-each (lambda (e) (entry-number-set! e #f)) (queue-front (outgoing-kept o)))
      (queue-replace! (outgoing-kept o) '())
      (put-back! (outgoing-urgent o) urgent)
      (let loop ([others others])
        (unless (null? others)
          (let*-values ([(lane) (entry-lane (car others))] [(its rest) (partition (lambda (e) (eqv? lane (entry-lane e))) others)])
            (loop rest)
            (put-back! (lane-entries (lane-of! o lane)) its)))))
    (outgoing-last-set! o number)
    (outgoing-unanswered-set! o 0)
    (outgoing-line-set! o (make-line))
    (outgoing-answers-each-part?-set! o answers-each-part?))

  ;; The entries that must not come late and that the other end has not
  ;; said it has.
  (define (outgoing-in-time o)
    (filter (lambda (e) (and (entry-asked e) (entry-bytes e))) (append (queue-front (outgoing-kept o)) (queue-front (outgoing-urgent o)))))

  ;; The messages that the other end cannot have whole.
  (define (outgoing-unwritten o)
    (map entry-message
      (filter (lambda (e) (and (entry-last? e) (entry-bytes e)))
        (append (queue-front (outgoing-urgent o))
          (apply append (map (lambda (l) (queue-front (lane-entries l))) (outgoing-lanes o)))))))

  ;; Takes back DROPPED, all entries of some messages that must not come
  ;; late. The other end is told of those that have a number, and of the
  ;; rest of a message whose beginning it has.
  (define (outgoing-drop! o dropped)
    (let ([urgent (queue-front (outgoing-urgent o))])
      (for-each (lambda (e) (entry-bytes-set! e #f)) dropped)
      (queue-replace! (outgoing-urgent o)
        (filter (lambda (e) (or (entry-bytes e) (and (eq? e (car urgent)) (not (entry-first? e))))) urgent))))

  (define (measure! o e now)
    (let* ([l (outgoing-line o)] [trip (- now (entry-written e))])
      (when (> trip 0)
        (unless (and (line-trip l) (< (line-trip l) trip))
          (line-trip-set! l trip)
          (line-trip-at-set! l now))
        ;; A part arrives whole or not at all, so up to one more was on its
        ;; way than has arrived. Without it a slow line that stood idle would
        ;; look slower than it is and be given too little for good.
        (when (entry-more? e)
          (let* ([arrived (+ part-size (- (line-arrived l) (entry-arrived e)))] [ahead (* (/ arrived trip) (+ (line-trip l) seconds-ahead))])
            (line-ahead-set! l (exact (round (max part-size (min most-ahead ahead)))))
            (line-ahead-at-set! l now))))))

  ;; NOW is #f for what a new connection's greeting tells, which says
  ;; nothing of the line.
  (define (outgoing-received! o number now)
    (let loop ([newest #f])
      (let ([e (and (not (queue-empty? (outgoing-kept o))) (car (queue-front (outgoing-kept o))))] [l (outgoing-line o)])
        (cond
          [(and e (<= (entry-number e) number))
           (dequeue! (outgoing-kept o))
           (outgoing-unanswered-set! o (fx- (outgoing-unanswered o) (entry-size e)))
           (line-arrived-set! l (+ (line-arrived l) (entry-size e)))
           (loop e)]
          [(and newest now) (measure! o newest now)]))))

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
      all))

  ;; In a greeting, that this end answers as below. An end that does not
  ;; say so answers only each 64 KB.
  (define answers-each-part 'answers-each-part)

  ;; When this end says how far it got, by which the other measures the
  ;; line: after each part, but some time apart on a fast line, where each
  ;; costs Tuna a turn of its loop, unless much has come since.
  (define answer-seconds .02)
  (define answer-bytes 65536)

  (define-record-type answers
    (sealed #t)
    (fields (mutable unsaid) (mutable given))
    (protocol (lambda (new) (lambda () (new 0 -inf.0)))))

  (define (answers-part! a bytes) (answers-unsaid-set! a (fx+ (answers-unsaid a) (fxmax 1 (bytevector-length bytes)))))

  (define (answers-at-once! a) (answers-unsaid-set! a answer-bytes))

  ;; When to answer, or #f while there is nothing to say.
  (define (answers-due a)
    (cond
      [(fx= 0 (answers-unsaid a)) #f]
      [(fx>= (answers-unsaid a) answer-bytes) -inf.0]
      [else (+ (answers-given a) answer-seconds)]))

  (define (answers-given! a now)
    (answers-unsaid-set! a 0)
    (answers-given-set! a now)))
