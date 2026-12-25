#!chezscheme
(library (fit)
  (export
    fit-fold
    &fit-error fit-error? fit-error-offset

    fit-message? fit-message-number fit-message-name
    fit-ref fit-units fit-fields
    fit-raw-ref fit-raw-type fit-raw-fields

    fit-developer-fields
    fit-developer-field? fit-developer-field-data-index fit-developer-field-number
    fit-developer-field-name fit-developer-field-units fit-developer-field-base-type
    fit-developer-field-raw-value fit-developer-field-value
    fit-developer-field-native-message fit-developer-field-native-field

    fit-epoch fit-semicircles->degrees)
  (import (chezscheme) (fit message))

  (define-condition-type &fit-error &error
    make-fit-error fit-error?
    (offset fit-error-offset))

  (define (broken offset message . irritants)
    (raise (condition
             (make-fit-error offset)
             (make-who-condition 'fit-fold)
             (make-format-condition)
             (make-message-condition message)
             (make-irritants-condition irritants))))

  ;; CRC-16/ARC, as the FIT protocol uses.
  (define crc-table
    (let ([table (make-fxvector 256)])
      (do ([i 0 (fx+ i 1)])
          ((fx= i 256) table)
        (let loop ([c i] [k 0])
          (if (fx< k 8)
              (loop (if (fxodd? c) (fxxor (fxsrl c 1) #xa001) (fxsrl c 1)) (fx+ k 1))
              (fxvector-set! table i c))))))

  (define (crc16 bytes start end)
    (let loop ([i start] [crc 0])
      (if (fx< i end)
          (loop (fx+ i 1)
            (fxxor (fxsrl crc 8)
              (fxvector-ref crc-table (fxand (fxxor crc (bytevector-u8-ref bytes i)) #xff))))
          crc)))

  (define (u16 bytes pos big?)
    (bytevector-u16-ref bytes pos (if big? (endianness big) (endianness little))))

  ;; The definition message at pos, and the position after it. end is where
  ;; the records end.
  (define (read-definition bytes pos end developer? accumulators)
    (define (need stop)
      (when (fx> stop end)
        (broken pos "a definition message runs past the end of the records")))
    (need (fx+ pos 6))
    (let ([architecture (bytevector-u8-ref bytes (fx+ pos 2))])
      (unless (fx<= architecture 1)
        (broken (fx+ pos 2) "unknown byte order ~a" architecture))
      (let* ([big? (fx= architecture 1)]
             [number (u16 bytes (fx+ pos 3) big?)]
             [count (bytevector-u8-ref bytes (fx+ pos 5))]
             [after (fx+ pos 6 (fx* count 3))])
        (need after)
        (let loop ([at (fx+ pos 6)] [offset 0] [slots '()])
          (if (fx< at after)
              (let ([field (bytevector-u8-ref bytes at)]
                    [size (bytevector-u8-ref bytes (fx+ at 1))]
                    [base (fxand (bytevector-u8-ref bytes (fx+ at 2)) #x1f)])
                (cond
                  [(fx= size 0) (loop (fx+ at 3) offset slots)]
                  [(fx>= base base-type-count)
                   (broken (fx+ at 2) "unknown base type ~a" (bytevector-u8-ref bytes (fx+ at 2)))]
                  [else
                   (loop (fx+ at 3) (fx+ offset size)
                     (cons (make-slot field base offset size) slots))]))
              (let ([slots (list->vector (reverse slots))])
                (define (finish developers after)
                  (values (make-definition number big? slots (list->vector (reverse developers))
                            accumulators)
                    after))
                (if (not developer?)
                    (finish '() after)
                    (begin
                      (need (fx+ after 1))
                      (let ([stop (fx+ after 1 (fx* (bytevector-u8-ref bytes after) 3))])
                        (need stop)
                        (let loop ([at (fx+ after 1)] [offset offset] [developers '()])
                          (if (fx< at stop)
                              (let ([field (bytevector-u8-ref bytes at)]
                                    [size (bytevector-u8-ref bytes (fx+ at 1))]
                                    [data-index (bytevector-u8-ref bytes (fx+ at 2))])
                                (if (fx= size 0)
                                    (loop (fx+ at 3) offset developers)
                                    (loop (fx+ at 3) (fx+ offset size)
                                      (cons (make-developer-slot data-index field offset size)
                                        developers))))
                              (finish developers stop))))))))))))

  ;; The records of one FIT file, from pos to end.
  (define (read-records proc seed bytes pos end)
    (define definitions (make-vector 16 #f))
    (define last-timestamp #f)
    (define accumulators (make-accumulators))
    (define descriptions (make-eqv-hashtable))
    (define generation 1)

    ;; The descriptions of a definition's developer fields as they stand,
    ;; looked up again only after a new field_description.
    (define (developer-descriptions definition)
      (unless (eqv? (definition-generation definition) generation)
        (definition-descriptions-set! definition
          (vector-map
            (lambda (s)
              (hashtable-ref descriptions
                (fx+ (fx* (developer-slot-data-index s) 256) (developer-slot-number s))
                #f))
            (definition-developers definition)))
        (definition-generation-set! definition generation))
      (definition-descriptions definition))

    (define (describe! m at)
      (let-values ([(key description) (message-description m)])
        (when key
          (let ([base (description-base-type description)])
            (when (and base (fx>= (fxand base #x1f) base-type-count))
              (broken at "a field_description gives the unknown base type ~a" base)))
          (hashtable-set! descriptions key description)
          (set! generation (fx+ generation 1)))))

    (define (data acc at local time-offset)
      (let ([definition (vector-ref definitions local)])
        (unless definition
          (broken at "no definition for local message type ~a" local))
        (let* ([start (fx+ at 1)]
               [after (fx+ start (definition-size definition))])
          (when (fx> after end)
            (broken at "a data message runs past the end of the records"))
          (let ([explicit
                 (let ([s (definition-timestamp definition)])
                   (and s
                        (let ([x (bytevector-u32-ref bytes (fx+ start (slot-offset s))
                                   (if (definition-big? definition)
                                       (endianness big)
                                       (endianness little)))])
                          (and (not (eqv? x #xffffffff)) x))))]
                [compressed
                 (and time-offset
                      (begin
                        (unless last-timestamp
                          (broken at "a compressed timestamp header with no timestamp before it"))
                        (logand (+ last-timestamp
                                   (fxand (fx- time-offset (fxand last-timestamp 31)) 31))
                                #xffffffff)))])
            (cond
              [explicit (set! last-timestamp explicit)]
              [compressed (set! last-timestamp compressed)])
            (let ([m (make-message definition bytes start (and (not explicit) compressed)
                       (if (fx= (vector-length (definition-developers definition)) 0)
                           '#()
                           (developer-descriptions definition)))])
              (when (eqv? (definition-number definition) 206)
                (describe! m at))
              (unless (null? (definition-collects definition))
                (message-collect! m))
              (when (definition-accumulates? definition)
                (message-expand! m accumulators))
              (values (proc acc m) after))))))

    (let loop ([acc seed] [pos pos])
      (if (fx>= pos end)
          acc
          (let ([header (bytevector-u8-ref bytes pos)])
            (cond
              [(fxlogtest header #x80)
               (let-values ([(acc after)
                             (data acc pos (fxand (fxsrl header 5) 3) (fxand header 31))])
                 (loop acc after))]
              [(fxlogtest header #x40)
               (let-values ([(definition after)
                             (read-definition bytes pos end (fxlogtest header #x20) accumulators)])
                 (vector-set! definitions (fxand header 15) definition)
                 (loop acc after))]
              [else
               (let-values ([(acc after) (data acc pos (fxand header 15) #f)])
                 (loop acc after))])))))

  ;; Checks the header and both CRCs of the FIT file that starts at pos, and
  ;; returns where its records start and end.
  (define (read-header bytes pos)
    (define length (bytevector-length bytes))
    (define (truncated)
      (broken length "the file ends early"))
    (define size (bytevector-u8-ref bytes pos))
    (define (not-fit)
      (broken pos (if (eqv? pos 0) "not a FIT file" "data after a FIT file that is not another one")))
    (unless (or (fx= size 12) (fx= size 14)) (not-fit))
    (when (fx> (fx+ pos size) length) (truncated))
    (unless (and (eqv? (bytevector-u8-ref bytes (fx+ pos 8)) (char->integer #\.))
                 (eqv? (bytevector-u8-ref bytes (fx+ pos 9)) (char->integer #\F))
                 (eqv? (bytevector-u8-ref bytes (fx+ pos 10)) (char->integer #\I))
                 (eqv? (bytevector-u8-ref bytes (fx+ pos 11)) (char->integer #\T)))
      (not-fit))
    (let ([version (bytevector-u8-ref bytes (fx+ pos 1))])
      (when (fx> (fxsrl version 4) 2)
        (broken (fx+ pos 1) "unsupported protocol version ~a" (fxsrl version 4))))
    (when (fx= size 14)
      (let ([crc (u16 bytes (fx+ pos 12) #f)])
        ;; Zero means the writer left the header CRC out.
        (unless (or (fx= crc 0) (fx= crc (crc16 bytes pos (fx+ pos 12))))
          (broken (fx+ pos 12) "header CRC mismatch"))))
    (let* ([records (fx+ pos size)]
           [data-size (bytevector-u32-ref bytes (fx+ pos 4) (endianness little))]
           [end (+ records data-size)])
      (when (> (+ end 2) length) (truncated))
      (unless (fx= (u16 bytes end #f) (crc16 bytes pos end))
        (broken end "CRC mismatch"))
      (values records end)))

  ;; Calls (proc accumulator message) on every data message of every FIT file
  ;; chained in bytes, in order, and returns the last accumulator. Each FIT
  ;; file's CRCs are checked before any of its messages is delivered.
  (define (fit-fold proc seed bytes)
    (unless (procedure? proc)
      (assertion-violation 'fit-fold "not a procedure" proc))
    (unless (bytevector? bytes)
      (assertion-violation 'fit-fold "not a bytevector" bytes))
    ;; Messages read their values from the bytes when asked, so they hold a
    ;; copy the caller cannot change.
    (let ([bytes (bytevector-copy bytes)])
      (when (fx= (bytevector-length bytes) 0)
        (broken 0 "not a FIT file"))
      (let loop ([acc seed] [pos 0])
        (let-values ([(records end) (read-header bytes pos)])
          (let ([acc (read-records proc acc bytes records end)]
                [next (fx+ end 2)])
            (if (fx< next (bytevector-length bytes))
                (loop acc next)
                acc)))))))
