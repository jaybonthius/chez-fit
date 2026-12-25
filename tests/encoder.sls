#!chezscheme
;; Builds FIT files byte by byte, so a test says exactly what a file holds,
;; including what a well-behaved writer never writes.
(library (encoder)
  (export definition data compressed pack fit-file records crc message-list read-one)
  (import (chezscheme) (fit))

  (define types
    '((enum #x00 1) (sint8 #x01 1) (uint8 #x02 1) (sint16 #x83 2) (uint16 #x84 2)
      (sint32 #x85 4) (uint32 #x86 4) (string #x07 1) (float32 #x88 4) (float64 #x89 8)
      (uint8z #x0a 1) (uint16z #x8b 2) (uint32z #x8c 4) (byte #x0d 1) (sint64 #x8e 8)
      (uint64 #x8f 8) (uint64z #x90 8)))

  (define (type-code type) (cadr (assq type types)))
  (define (type-size type) (caddr (assq type types)))

  (define (order big?) (if big? (endianness big) (endianness little)))

  (define (bytes . parts)
    (call-with-bytevector-output-port
      (lambda (port)
        (let put ([x parts])
          (cond
            [(bytevector? x) (put-bytevector port x)]
            [(pair? x) (put (car x)) (put (cdr x))]
            [(null? x) (values)]
            [else (put-u8 port x)])))))

  (define (integer value size big?)
    (let ([out (make-bytevector size)])
      (bytevector-uint-set! out 0 (mod value (expt 256 size)) (order big?) size)
      out))

  ;; (number type) or (number type count); (number (size base-byte)) writes a
  ;; definition that does not hold together.
  (define (field-definition spec)
    (let ([number (car spec)]
          [type (cadr spec)])
      (if (pair? type)
          (bytes number (car type) (cadr type))
          (bytes number
            (* (type-size type) (if (pair? (cddr spec)) (caddr spec) 1))
            (type-code type)))))

  ;; developers is a list of (field-number size developer-data-index).
  (define definition
    (case-lambda
      [(local global fields) (definition local global fields '() #f)]
      [(local global fields developers) (definition local global fields developers #f)]
      [(local global fields developers big?)
       (bytes (logor #x40 (if (null? developers) 0 #x20) local)
         0 (if big? 1 0) (integer global 2 big?) (length fields)
         (map field-definition fields)
         (if (null? developers)
             '()
             (list (length developers)
                   (map (lambda (d) (apply bytes d)) developers))))]))

  (define (data local . content)
    (bytes local content))

  (define (compressed local offset . content)
    (bytes (logor #x80 (ash local 5) offset) content))

  ;; (pack big? (type value) ...), where value is a number, a list of numbers,
  ;; or for string a list of the bytes' count and the strings, each written
  ;; with its NUL and the rest of the field zeros.
  (define (pack big? . items)
    (bytes
      (map (lambda (item)
             (let ([type (car item)]
                   [value (cadr item)])
               (define (one x)
                 (case type
                   [(float32)
                    (let ([out (make-bytevector 4)])
                      (if (and (integer? x) (exact? x) (= x #xffffffff))
                          (bytevector-u32-set! out 0 x (order big?))
                          (bytevector-ieee-single-set! out 0 x (order big?)))
                      out)]
                   [(float64)
                    (let ([out (make-bytevector 8)])
                      (if (and (integer? x) (exact? x) (= x #xffffffffffffffff))
                          (bytevector-u64-set! out 0 x (order big?))
                          (bytevector-ieee-double-set! out 0 x (order big?)))
                      out)]
                   [else (integer x (type-size type) big?)]))
               (cond
                 [(eq? type 'string)
                  (let ([text (bytes (map (lambda (s) (bytes (string->utf8 s) 0)) (cdr value)))])
                    (bytes text (make-bytevector (- (car value) (bytevector-length text)) 0)))]
                 [(list? value) (bytes (map one value))]
                 [else (one value)])))
        items)))

  ;; CRC-16/ARC bit by bit, so the tests do not share the decoder's table.
  (define (crc bv)
    (let loop ([i 0] [c 0])
      (if (= i (bytevector-length bv))
          c
          (let bit ([c (logxor c (bytevector-u8-ref bv i))] [k 0])
            (if (< k 8)
                (bit (if (odd? c) (logxor (ash c -1) #xa001) (ash c -1)) (+ k 1))
                (loop (+ i 1) c))))))

  (define (records . parts)
    (bytes parts))

  ;; A whole FIT file around its records. header is 14, 12, or 14-no-crc.
  (define fit-file
    (case-lambda
      [(body) (fit-file body 14)]
      [(body header)
       (let* ([size (if (eqv? header 12) 12 14)]
              [start (bytes size #x20 (integer 2132 2 #f)
                       (integer (bytevector-length body) 4 #f) (string->utf8 ".FIT"))]
              [head (case header
                      [(12) start]
                      [(14) (bytes start (integer (crc start) 2 #f))]
                      [else (bytes start 0 0)])]
              [whole (bytes head body)])
         (bytes whole (integer (crc whole) 2 #f)))]))

  (define (message-list bv)
    (reverse (fit-fold (lambda (acc m) (cons m acc)) '() bv)))

  ;; The messages of one file holding these records.
  (define (read-one . parts)
    (message-list (fit-file (bytes parts)))))
