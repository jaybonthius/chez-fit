#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

(define records-of-one
  (records (definition 0 0 '((0 enum) (4 uint32)))
           (data 0 (pack #f '(enum 4) '(uint32 1000000000)))))

(define (numbers bv) (map fit-message-number (message-list bv)))

(define (offset bv)
  (guard (c [(and (fit-error? c) (error? c) (who-condition? c) (message-condition? c))
             (check-equal? 'fit-fold (condition-who c))
             (fit-error-offset c)])
    (message-list bv)
    'read))

(define (with-byte bv at byte)
  (let ([out (bytevector-copy bv)])
    (bytevector-u8-set! out at byte)
    out))

(define (append-bytes . parts)
  (call-with-bytevector-output-port
    (lambda (port) (for-each (lambda (p) (put-bytevector port p)) parts))))

(define (reseal bv)
  (let* ([n (bytevector-length bv)]
         [body (make-bytevector (- n 2))])
    (bytevector-copy! bv 0 body 0 (- n 2))
    (append-bytes body
      (let ([c (crc body)])
        (bytevector (logand c #xff) (ash c -8))))))

(test "headers of 14 and 12 bytes, with and without a header CRC"
  (for-each (lambda (header) (check-equal? '(0) (numbers (fit-file records-of-one header))))
    '(14 12 14-no-crc)))

(test "a header CRC that does not match"
  (let ([bv (fit-file records-of-one)])
    (check-equal? 12 (offset (reseal (with-byte bv 12 (logxor 1 (bytevector-u8-ref bv 12))))))))

(test "a longer header than 14 bytes is skipped over, its CRC still checked"
  (let* ([bv (fit-file records-of-one)]
         [end (bytevector-length bv)]
         [head (make-bytevector 14)]
         [body (make-bytevector (- end 16))])
    (bytevector-copy! bv 0 head 0 14)
    (bytevector-copy! bv 14 body 0 (- end 16))
    (bytevector-u8-set! head 0 16)
    (let ([c (let ([first (make-bytevector 12)])
               (bytevector-copy! head 0 first 0 12)
               (crc first))])
      (bytevector-u16-set! head 12 c (endianness little))
      (let ([longer (reseal (append-bytes head #vu8(7 7) body #vu8(0 0)))])
        (check-equal? '(0) (numbers longer))
        (check-equal? 12 (offset (reseal (with-byte longer 12 (logxor 1 (bytevector-u8-ref longer 12))))))))))

(test "a header of less than 12 bytes, or without .FIT"
  (let ([bv (fit-file records-of-one)])
    (check-equal? 0 (offset (with-byte bv 0 11)))
    (check-equal? 0 (offset (with-byte bv 8 (char->integer #\x))))
    (check-equal? 0 (offset (string->utf8 "<?xml version=\"1.0\"?><gpx></gpx>")))))

(test "protocol versions 1 and 2 are read, a later major version is not"
  (let ([bv (fit-file records-of-one 12)])
    (check-equal? '(0) (numbers (reseal (with-byte bv 1 #x10))))
    (check-equal? '(0) (numbers (reseal (with-byte bv 1 #x23))))
    (check-equal? 1 (offset (reseal (with-byte bv 1 #x30))))))

(test "the file CRC covers the header as well as the records"
  (for-each
    (lambda (header)
      (let* ([bv (fit-file records-of-one header)]
             [end (- (bytevector-length bv) 2)])
        (check-equal? end (offset (with-byte bv end (logxor 1 (bytevector-u8-ref bv end)))))
        (check-equal? end (offset (with-byte bv (- end 1) 0)))
        ;; A changed profile version in the header.
        (check-equal? (if (eqv? header 14) 12 end) (offset (with-byte bv 2 0)))))
    '(14 12 14-no-crc)))

(test "no message of a file is delivered before its CRC is checked"
  (let ([delivered 0]
        [bv (fit-file records-of-one)])
    (check-raises fit-error?
      (fit-fold (lambda (acc m) (set! delivered (+ delivered 1)) acc) #f
        (with-byte bv (- (bytevector-length bv) 1) (logxor 1 (bytevector-u8-ref bv (- (bytevector-length bv) 1))))))
    (check-equal? 0 delivered)))

(test "chained files are read in order, each on its own"
  (let ([other (fit-file (records (definition 0 20 '((3 uint8))) (data 0 (pack #f '(uint8 70)))) 12)])
    (check-equal? '(0 20 0) (numbers (append-bytes (fit-file records-of-one) other (fit-file records-of-one))))
    ;; A local message type does not carry over to the next file.
    (let* ([first (fit-file records-of-one)]
           [second (fit-file (data 0 (pack #f '(enum 4) '(uint32 1))))])
      (check-equal? (+ (bytevector-length first) 14) (offset (append-bytes first second))))
    ;; Nor does a timestamp for compressed headers.
    (let ([first (fit-file (records (definition 0 20 '((253 uint32)))
                                    (data 0 (pack #f '(uint32 1000000000)))))]
          [second (fit-file (records (definition 0 20 '()) (compressed 0 3)))])
      (check-equal? #f (fit-raw-ref (cadr (message-list (append-bytes first second))) 253)))))

(test "bytes after a file that are not another one"
  (let ([bv (fit-file records-of-one)])
    (check-equal? (bytevector-length bv) (offset (append-bytes bv (make-bytevector 20 0))))
    (check-equal? (bytevector-length bv) (offset (append-bytes bv (bytevector 11))))
    ;; A header begun and not finished is a file cut short.
    (check-equal? (+ 1 (bytevector-length bv)) (offset (append-bytes bv (bytevector 14))))))

(test "an empty input, and a file of no records"
  (check-equal? 0 (offset (bytevector)))
  (check-equal? '() (message-list (fit-file (bytevector))))
  (check-equal? 'seed (fit-fold (lambda (a m) 'called) 'seed (fit-file (bytevector)))))

(test "a file cut short anywhere"
  (let ([bv (fit-file records-of-one)])
    (do ([n 0 (+ n 1)])
        ((= n (bytevector-length bv)))
      (let ([cut (make-bytevector n)])
        (bytevector-copy! bv 0 cut 0 n)
        (check-equal? n (offset cut))))))

(test "both byte orders, the message number with them"
  (let ([messages (read-one (definition 0 20 '((5 uint32) (6 uint16)) '() #f)
                            (data 0 (pack #f '(uint32 100000) '(uint16 2500)))
                            (definition 1 #x1234 '((5 uint32) (6 uint16)) '() #t)
                            (data 1 (pack #t '(uint32 100000) '(uint16 2500))))])
    (check-equal? '(20 #x1234) (map fit-message-number messages))
    (check-equal? '(((5 . 100000) (6 . 2500)) ((5 . 100000) (6 . 2500)))
      (map fit-raw-fields messages))))

(test "a local message type defined again takes the new definition"
  (check-equal? '(20 21 21)
    (map fit-message-number
      (read-one (definition 15 20 '((3 uint8))) (data 15 1)
                (definition 15 21 '((0 uint8) (1 uint8))) (data 15 2 3) (data 15 4 5)))))

(test "compressed timestamp headers roll over every 32 seconds"
  (let ([messages (read-one (definition 0 20 '((253 uint32)))
                            (data 0 (pack #f '(uint32 1000000014)))   ; low 5 bits: 14
                            (definition 1 20 '((3 uint8)))
                            (compressed 1 17 100)
                            (compressed 1 14 101)                     ; 29 s later
                            (compressed 1 14 102)                     ; no time passes
                            (data 0 (pack #f '(uint32 1000000200)))
                            (compressed 1 9 103))])
    (check-equal? '(1000000014 1000000017 1000000046 1000000046 1000000200 1000000201)
      (map (lambda (m) (fit-raw-ref m 253)) messages))
    (check-equal? '((253 . 1000000017) (3 . 100)) (fit-raw-fields (cadr messages)))
    (check-equal? 'uint32 (fit-raw-type (cadr messages) 253))
    (check-equal? (+ 1000000017 fit-epoch) (fit-ref (cadr messages) 'timestamp))))

(test "a compressed header uses local message types 0 to 3"
  (let ([messages (read-one (definition 3 20 '((253 uint32))) (data 3 (pack #f '(uint32 1000000000)))
                            (definition 3 21 '((0 uint8))) (compressed 3 1 9))])
    (check-equal? 21 (fit-message-number (cadr messages)))))

(test "a timestamp the message holds wins over its compressed header"
  (let ([messages (read-one (definition 0 20 '((253 uint32)))
                            (data 0 (pack #f '(uint32 1000000000)))
                            (compressed 0 5 (pack #f '(uint32 1000000500)))
                            (compressed 0 21 (pack #f '(uint32 #xffffffff)))
                            (definition 1 20 '())
                            (compressed 1 22))])
    ;; The third's own timestamp is invalid, so its header's stands, counted
    ;; from the last valid one, and the fourth counts from it.
    (check-equal? '(1000000000 1000000500 1000000501 1000000502)
      (map (lambda (m) (fit-raw-ref m 253)) messages))
    (check-equal? '((253 . 1000000500)) (fit-raw-fields (cadr messages)))))

(define (records-offset . parts)
  (- (offset (fit-file (apply records parts))) 14))

(test "a compressed header with no timestamp before it gives a message without one"
  (let ([messages (read-one (definition 0 20 '((3 uint8)))
                            (compressed 0 3 70)
                            (compressed 0 9 71)
                            (definition 1 20 '((253 uint32)))
                            (data 1 (pack #f '(uint32 1000000000)))
                            (compressed 0 3 72))])
    (check-equal? '((heart-rate . 70)) (fit-fields (car messages)))
    (check-equal? '((3 . 70)) (fit-raw-fields (car messages)))
    (check-equal? #f (fit-ref (car messages) 'timestamp))
    (check-equal? #f (fit-raw-type (car messages) 253))
    (check-equal? '((heart-rate . 71)) (fit-fields (cadr messages)))
    (check-equal? 1000000003 (fit-raw-ref (cadddr messages) 253))))

(test "a data message of a local type never defined"
  (check-equal? 0 (records-offset (data 2 0)))
  (check-equal? 9 (records-offset (definition 0 20 '((3 uint8))) (data 1 0))))

(test "records that run past the data size"
  (check-equal? 9 (records-offset (definition 0 20 '((5 uint32))) (data 0 1 2 3)))
  (check-equal? 0 (records-offset (bytevector #x40 0 0 20 0)))
  (check-equal? 0 (records-offset (bytevector #x40 0 0 20 0 2 5 4 #x86)))
  (check-equal? 0 (records-offset (bytevector #x60 0 0 20 0 0)))
  (check-equal? 0 (records-offset (bytevector #x60 0 0 20 0 0 2 0 4 0))))

(test "an unknown byte order or base type"
  (check-equal? 2 (records-offset (bytevector #x40 0 2 20 0 0)))
  (check-equal? 8 (records-offset (definition 0 20 '((3 (1 #x11))))))
  (check-equal? 8 (records-offset (definition 0 20 '((3 (1 #x1f)))))))

(test "a base type is its number, whatever the other bits say"
  (check-equal? 500 (fit-raw-ref (car (read-one (definition 0 20 '((6 (2 #x04))))
                                                (data 0 (pack #f '(uint16 500)))))
                      6)))

(test "a field of no size is left out, and costs no bytes"
  (let ([m (car (read-one (definition 0 20 '((3 (0 2)) (4 uint8) (5 (0 #x1f))))
                          (data 0 9)))])
    (check-equal? '((4 . 9)) (fit-raw-fields m))))

(test "unknown message and field numbers are delivered"
  (let ([m (car (read-one (definition 0 #xff00 '((200 uint16))) (data 0 (pack #f '(uint16 5)))))])
    (check-equal? #xff00 (fit-message-number m))
    (check-equal? #f (fit-message-name m))
    (check-equal? '((200 . 5)) (fit-fields m))
    (check-equal? 5 (fit-ref m 200))
    (check-equal? #f (fit-ref m 'heart-rate))))

(test "fit-fold calls the procedure with the accumulator first, in file order"
  (check-equal? '(21 20 . start)
    (fit-fold (lambda (acc m) (cons (fit-message-number m) acc)) 'start
      (fit-file (records (definition 0 20 '()) (definition 1 21 '()) (data 0) (data 1))))))

(test "messages do not change with the caller's bytevector"
  (let* ([bv (fit-file records-of-one)]
         [m (car (message-list bv))])
    (bytevector-fill! bv 0)
    (check-equal? 1000000000 (fit-raw-ref m 4))))

(test "arguments are checked"
  (let ([m (car (message-list (fit-file records-of-one)))])
    (check-raises assertion-violation? (fit-fold 'not-a-procedure 0 (bytevector)))
    (check-raises assertion-violation? (fit-fold cons 0 "a string"))
    (check-raises assertion-violation? (fit-ref 'not-a-message 'type))
    (check-raises assertion-violation? (fit-ref m "type"))
    (check-raises assertion-violation? (fit-ref m 256))
    (check-raises assertion-violation? (fit-ref m -1))
    (check-raises assertion-violation? (fit-units m "type"))
    (check-raises assertion-violation? (fit-fields #f))
    (check-raises assertion-violation? (fit-raw-ref m 'type))
    (check-raises assertion-violation? (fit-raw-type m 300))
    (check-raises assertion-violation? (fit-raw-fields #f))
    (check-raises assertion-violation? (fit-developer-fields #f))
    (check-raises assertion-violation? (fit-message-number #f))
    (check-raises assertion-violation? (fit-message-name #f))
    (check-raises assertion-violation? (fit-semicircles->degrees "1"))))
