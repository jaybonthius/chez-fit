#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

(define (concatenate . parts)
  (call-with-bytevector-output-port
    (lambda (port) (for-each (lambda (p) (put-bytevector port p)) parts))))

(define (repeat n part)
  (call-with-bytevector-output-port
    (lambda (port) (do ([i 0 (+ i 1)]) ((= i n)) (put-bytevector port part)))))

(define (read-all bv)
  (fit-fold
    (lambda (count m)
      (fit-fields m)
      (fit-raw-fields m)
      (fit-ref m 'timestamp)
      (fit-ref m 'enhanced-speed)
      (fit-units m 'distance)
      (for-each fit-developer-field-value (fit-developer-fields m))
      (+ count 1))
    0 bv))

(define sample
  (records
    (definition 0 0 '((0 enum) (1 uint16) (4 uint32) (8 string 6)))
    (data 0 (pack #f '(enum 4) '(uint16 1) '(uint32 1000000000) '(string (6 "ab" "c"))))
    (definition 1 206 '((0 uint8) (1 uint8) (2 uint8) (3 string 4) (6 uint8)))
    (data 1 (pack #f '(uint8 0) '(uint8 0) '(uint8 #x84) '(string (4 "P")) '(uint8 10)))
    (definition 2 20 '((253 uint32) (6 uint16) (8 byte 3) (18 uint8) (69 uint8 2) (200 float64))
      '((0 4 0) (1 2 0)))
    (data 2 (pack #f '(uint32 1000000001) '(uint16 2500) '(byte (1 2 3)) '(uint8 9)
                  '(uint8 (10 255)) '(float64 1.5) '(uint16 (100 200)) '(uint16 1)))
    (definition 3 21 '((0 enum) (3 uint32)) '() #t)
    (compressed 3 4 (pack #t '(enum 42) '(uint32 #x01020304)))
    (definition 0 132 '((9 uint32) (10 byte 6)))
    (data 0 (pack #f '(uint32 2048) '(byte (1 2 3 4 5 6))))))

;; 12-byte header, so that resealing only has the file's CRC to make.
(define (seal body) (fit-file body 12))

(define (reads-or-refuses bv)
  (guard (c [(fit-error? c) #t])
    (read-all bv)
    #t))

(test "the sample reads"
  (check-equal? 5 (read-all (seal sample))))

(test "the sample cut short anywhere, resealed, reads or is refused"
  (do ([n 0 (+ n 1)])
      ((> n (bytevector-length sample)))
    (let ([cut (make-bytevector n)])
      (bytevector-copy! sample 0 cut 0 n)
      (check (reads-or-refuses (seal cut))))))

(test "every byte of the sample changed, resealed, reads or is refused"
  (do ([at 0 (+ at 1)])
      ((= at (bytevector-length sample)))
    (for-each
      (lambda (value)
        (let ([changed (bytevector-copy sample)])
          (bytevector-u8-set! changed at value)
          (check (reads-or-refuses (seal changed)))))
      (list 0 1 2 3 4 5 8 13 31 32 64 96 127 128 160 192 254 255
            (logxor #x80 (bytevector-u8-ref sample at))))))

(test "random records"
  (random-seed 1)
  (do ([trial 0 (+ trial 1)])
      ((= trial 3000))
    (let ([body (make-bytevector (random 300))])
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length body)))
        (bytevector-u8-set! body i (random 256)))
      (check (reads-or-refuses (seal body)))
      ;; And after good definitions.
      (check (reads-or-refuses (seal (concatenate sample body)))))))

(test "random bytes as a whole file"
  (random-seed 2)
  (do ([trial 0 (+ trial 1)])
      ((= trial 3000))
    (let ([bv (make-bytevector (random 64))])
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length bv)))
        (bytevector-u8-set! bv i (random 256)))
      (check (reads-or-refuses bv)))))

(test "a header that claims 4 GiB is refused without allocating for it"
  (let ([bv (fit-file sample)])
    (bytevector-u32-set! bv 4 #xffffffff (endianness little))
    (bytevector-u16-set! bv 12 0 (endianness little))
    (let ([before (bytes-allocated)])
      (check-raises fit-error? (read-all bv))
      (check (< (- (bytes-allocated) before) 1000000)))))

;; The fastest of three runs' CPU time outside the collector, whose share
;; grows with the heap and would hide whether the decoder's own work is
;; linear.
(define (best-seconds thunk)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (thunk)
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (+ k 1) (if best (min best t) t))))))))

(define (retained-bytes bv)
  (collect (collect-maximum-generation))
  (let* ([before (bytes-allocated)]
         [all (fit-fold (lambda (acc m) (fit-fields m) (cons m acc)) '() bv)])
    (collect (collect-maximum-generation))
    (let ([after (bytes-allocated)])
      (keep-live all)
      (- after before))))

;; Input eight times as large takes less than three times eight times as
;; long: time linear in the size passes with room for noise, while quadratic
;; time takes about 64 times as long. A data message can be one byte, so the
;; messages kept are allowed a record and a pair, 96 bytes, for each byte.
(define (check-linear name make-body n)
  (let* ([small (seal (make-body n))]
         [large (seal (make-body (* 8 n)))]
         [small-seconds (best-seconds (lambda () (read-all small)))]
         [large-seconds (best-seconds (lambda () (read-all large)))]
         [ratio (/ large-seconds (max small-seconds 1e-4))]
         [memory (/ (retained-bytes large) (bytevector-length large))])
    (when (getenv "FIT_TIMINGS")
      (printf "~a: ~a bytes, ~,4f s, ~,1f kept a byte\n" name (bytevector-length large) large-seconds memory))
    (unless (and (< ratio 24) (< memory 96))
      (printf "~a: ~a bytes in ~,4f s, ~a bytes in ~,4f s, ~,1f bytes kept a byte\n"
        name (bytevector-length small) small-seconds (bytevector-length large) large-seconds memory))
    (check (< ratio 24))
    (check (< memory 96))))

(define (copies count number type) (make-list count (list number type)))

(test "time and memory are linear in the input"
  (check-linear "tiny messages"
    (lambda (n) (concatenate (definition 0 20 '()) (repeat n (data 0)))) 30000)
  (check-linear "expanded values kept"
    (lambda (n)
      (concatenate (definition 0 20 '((8 byte 3))) (repeat n (data 0 (bytevector 1 2 3))))) 10000)
  (check-linear "definitions"
    (lambda (n) (repeat n (definition 0 20 '()))) 30000)
  (check-linear "definitions of many fields"
    (lambda (n) (repeat n (definition 0 20 (copies 255 6 'uint8)))) 100)
  (check-linear "definitions of fields with components"
    (lambda (n)
      (repeat n (concatenate (definition 0 20 '((8 byte 3))) (data 0 (bytevector 1 2 3))))) 3000)
  (check-linear "one field with components 255 times a message"
    (lambda (n)
      (concatenate (definition 0 20 (copies 255 6 'uint8))
        (repeat n (data 0 (make-bytevector 255 1))))) 100)
  (check-linear "a field with subfields 255 times a message, its reference absent"
    (lambda (n)
      (concatenate (definition 0 21 (copies 255 3 'uint8))
        (repeat n (data 0 (make-bytevector 255 1))))) 100)
  (check-linear "a field with subfields beside a long reference"
    (lambda (n)
      (concatenate (definition 0 21 (cons '(0 byte 255) (copies 254 3 'uint8)))
        (repeat n (data 0 (make-bytevector 509 1))))) 100)
  (check-linear "an accumulated field 255 times a message"
    (lambda (n)
      (concatenate (definition 0 20 (copies 255 18 'uint8))
        (repeat n (data 0 (make-bytevector 255 1))))) 100)
  (check-linear "many developer fields between descriptions"
    (lambda (n)
      (concatenate
        (definition 1 206 '((0 uint8) (1 uint8) (2 uint8)))
        (definition 0 20 '() (make-list 255 '(0 1 0)))
        (repeat n (concatenate (data 1 (bytevector 0 0 2)) (data 0 (make-bytevector 255 1))))))
    50)
  (check-linear "a new developer field described each time"
    (lambda (n)
      (concatenate
        (definition 1 206 '((0 uint8) (1 uint8) (2 uint8)))
        (call-with-bytevector-output-port
          (lambda (port)
            (do ([i 0 (+ i 1)]) ((= i n))
              (put-bytevector port (data 1 (bytevector (quotient (mod i 60000) 256) (mod i 256) 2))))))))
    5000)
  (let ([one (seal (concatenate (definition 0 20 '()) (data 0)))])
    (let ([small (repeat 2000 one)] [large (repeat 16000 one)])
      (check (< (/ (best-seconds (lambda () (read-all large)))
                   (max 1e-4 (best-seconds (lambda () (read-all small)))))
                24)))))
