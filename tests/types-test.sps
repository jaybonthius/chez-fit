#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

(define (raw type value big?)
  (let ([count (cond
                 [(eq? type 'string) (car value)]
                 [(list? value) (length value)]
                 [else 1])])
    (fit-raw-ref
      (car (read-one (definition 0 #xff00 (list (list 0 type count)) '() big?)
                     (data 0 (pack big? (list type value)))))
      0)))

;; (type invalid value ...)
(define numbers
  '((enum #xff 0 254)
    (sint8 #x7f -128 -1 126)
    (uint8 #xff 0 254)
    (sint16 #x7fff -32768 -2 32766)
    (uint16 #xffff 0 513)
    (sint32 #x7fffffff -2147483648 -3 2147483646)
    (uint32 #xffffffff 0 16909060)
    (uint8z 0 1 255)
    (uint16z 0 1 65535)
    (uint32z 0 1 4294967295)
    (float32 #xffffffff 0.0 -1.5 3.25)
    (float64 #xffffffffffffffff 0.0 -1.5 1e300)
    (sint64 #x7fffffffffffffff -9223372036854775808 -4 72623859790382856)
    (uint64 #xffffffffffffffff 0 72623859790382856)
    (uint64z 0 1 18446744073709551615)))

(test "every numeric base type, its values and its invalid value, in both byte orders"
  (for-each
    (lambda (entry)
      (let ([type (car entry)]
            [invalid (cadr entry)]
            [values (cddr entry)])
        (for-each
          (lambda (big?)
            (check-equal? #f (raw type invalid big?))
            (for-each (lambda (x) (check-equal? x (raw type x big?))) values)
            (check-equal? (list->vector values) (raw type values big?))
            (check-equal? (vector (car values) #f) (raw type (list (car values) invalid) big?))
            (check-equal? #f (raw type (list invalid invalid) big?)))
          '(#f #t))))
    numbers))

(test "a float that is not a number is a value unless it has the invalid bits"
  (check (nan? (raw 'float32 +nan.0 #f)))
  (check (nan? (raw 'float64 +nan.0 #t)))
  (check-equal? +inf.0 (raw 'float32 +inf.0 #f)))

(test "bytes are a bytevector, invalid only when all of them are"
  (check-equal? #vu8(1 255 3) (raw 'byte '(1 255 3) #f))
  (check-equal? #vu8(1 255 3) (raw 'byte '(1 255 3) #t))
  (check-equal? #vu8(7) (raw 'byte 7 #f))
  (check-equal? #f (raw 'byte 255 #f))
  (check-equal? #f (raw 'byte '(255 255) #f)))

(test "strings end at their NUL, and an empty one is invalid"
  (check-equal? "run" (raw 'string '(8 "run") #f))
  (check-equal? "run" (raw 'string '(4 "run") #t))
  (check-equal? #f (raw 'string '(4 "") #f))
  (check-equal? #f (raw 'string '(1 "") #f))
  (check-equal? "caf\xe9; \x20ac;" (raw 'string '(12 "caf\xe9; \x20ac;") #f)))

(define (string-of . bytes)
  (fit-raw-ref
    (car (read-one (definition 0 #xff00 (list (list 0 'string (length bytes))))
                   (data 0 (apply bytevector bytes))))
    0))

(test "a string without a NUL takes the whole field"
  (check-equal? "ab" (string-of 97 98)))

(test "several strings in a field are a vector, with #f for an empty one"
  (check-equal? '#("a" "bc") (string-of 97 0 98 99 0 0 0))
  (check-equal? '#("a" #f "b") (string-of 97 0 0 98))
  (check-equal? '#(#f "b") (string-of 0 98 0)))

(test "bytes that are not UTF-8 become U+FFFD"
  (check-equal? "a\xfffd;b" (string-of 97 #xff 98 0))
  (check-equal? "\xfffd;" (string-of #xc3 0)))

(test "a size that is not a multiple of the type's gives the bytes"
  (let ([m (car (read-one (definition 0 #xff00 '((0 (3 #x84)) (1 (1 #x86)) (2 (6 #x86)) (3 (2 #x86))))
                          (data 0 1 2 3 4 5 6 7 8 9 10 255 255)))])
    (check-equal? '((0 . #vu8(1 2 3)) (1 . #vu8(4)) (2 . #vu8(5 6 7 8 9 10)) (3 . #f))
      (fit-raw-fields m))
    (check-equal? 'uint16 (fit-raw-type m 0))
    (check-equal? #f (fit-raw-type m 9))))

(test "the raw type of each base type"
  (let ([types '(enum sint8 uint8 sint16 uint16 sint32 uint32 string float32 float64
                 uint8z uint16z uint32z byte sint64 uint64 uint64z)])
    (for-each
      (lambda (type)
        (let ([m (car (read-one (definition 0 #xff00 (list (list 0 type)))
                                (data 0 (make-bytevector
                                          (case type
                                            [(sint16 uint16 uint16z) 2]
                                            [(sint32 uint32 uint32z float32) 4]
                                            [(float64 sint64 uint64 uint64z) 8]
                                            [else 1])
                                          1))))])
          (check-equal? type (fit-raw-type m 0))))
      types)))

(test "a field number given twice is found where it first appears, and listed twice"
  (let ([m (car (read-one (definition 0 20 '((3 uint8) (4 uint8) (3 uint8))) (data 0 60 90 61)))])
    (check-equal? 60 (fit-ref m 'heart-rate))
    (check-equal? 60 (fit-raw-ref m 3))
    (check-equal? '((3 . 60) (4 . 90) (3 . 61)) (fit-raw-fields m))
    (check-equal? '((heart-rate . 60) (cadence . 90) (heart-rate . 61)) (fit-fields m))))

(test "a timestamp given twice is the first"
  (let ([messages (read-one (definition 0 20 '((253 uint32) (3 uint8) (253 uint32)))
                            (data 0 (pack #f '(uint32 1000000000) '(uint8 1) '(uint32 1000000500)))
                            (definition 1 20 '())
                            (compressed 1 2))])
    (check-equal? 1000000000 (fit-raw-ref (car messages) 253))
    ;; The next compressed header counts from the first too.
    (check-equal? 1000000002 (fit-raw-ref (cadr messages) 253))))
