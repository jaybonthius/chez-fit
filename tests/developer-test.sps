#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

(define describe
  (definition 1 206 '((0 uint8) (1 uint8) (2 uint8) (3 string 8) (6 uint8) (7 sint8) (8 string 4)
                      (14 uint16) (15 uint8))))

(define (description index number base name scale offset units)
  (data 1 (pack #f (list 'uint8 index) (list 'uint8 number) (list 'uint8 base)
                (list 'string (list 8 name)) (list 'uint8 scale) (list 'sint8 offset)
                (list 'string (list 4 units)) '(uint16 #xffff) '(uint8 #xff))))

(define (view d)
  (list (fit-developer-field-data-index d) (fit-developer-field-number d)
        (fit-developer-field-name d) (fit-developer-field-units d)
        (fit-developer-field-base-type d) (fit-developer-field-raw-value d)
        (fit-developer-field-value d)))

(define (developer-views . parts)
  (map (lambda (m) (map view (fit-developer-fields m)))
    (filter (lambda (m) (eqv? (fit-message-number m) 20))
      (apply read-one parts))))

(test "a described developer field has its name, units and type"
  (check-equal? '(((0 0 "Power" "W" uint16 250 250)))
    (developer-views describe (description 0 0 #x84 "Power" 255 127 "W")
      (definition 0 20 '((3 uint8)) '((0 2 0))) (data 0 150 (pack #f '(uint16 250))))))

(test "a description's scale and offset apply"
  (check-equal? '(((0 1 "Temp" "C" sint16 2000 25.0)))
    (developer-views describe (description 0 1 #x83 "Temp" 100 -5 "C")
      (definition 0 20 '() '((1 2 0))) (data 0 (pack #f '(sint16 2000))))))

(test "arrays, strings and invalid values"
  (check-equal? '(((0 2 "Balance" #f uint8 #(50 #f) #(50 #f))
                   (0 3 "Note" #f string "up" "up")
                   (0 4 "Gone" #f uint16 #f #f)))
    (developer-views describe
      (description 0 2 2 "Balance" 255 127 "")
      (description 0 3 7 "Note" 255 127 "")
      (description 0 4 #x84 "Gone" 255 127 "")
      (definition 0 20 '() '((2 2 0) (3 4 0) (4 2 0)))
      (data 0 50 255 (pack #f '(string (4 "up")) '(uint16 #xffff))))))

(test "a developer field nothing describes is its bytes"
  (check-equal? '(((7 9 #f #f byte #vu8(1 2 3) #vu8(1 2 3))))
    (developer-views (definition 0 20 '() '((9 3 7))) (data 0 1 2 3))))

(test "a description without a base type leaves the bytes"
  (check-equal? '(((0 0 "Raw" #f byte #vu8(255 255) #vu8(255 255))))
    (developer-views describe (description 0 0 #xff "Raw" 255 127 "")
      (definition 0 20 '() '((0 2 0))) (data 0 255 255))))

(test "a later description changes the records after it only"
  (check-equal? '(((0 0 #f #f byte #vu8(1) #vu8(1)))
                  ((0 0 "One" #f uint8 2 2))
                  ((0 0 "Two" #f uint8 3 30.0)))
    (developer-views (definition 0 20 '() '((0 1 0)))
      (data 0 1)
      describe (description 0 0 2 "One" 255 127 "")
      (data 0 2)
      (description 0 0 2 "Two" 1 -27 "")
      (data 0 3))))

(test "the same field number from two developers"
  (check-equal? '(((0 0 "A" #f uint8 1 1) (1 0 "B" #f uint8 2 2)))
    (developer-views describe (description 0 0 2 "A" 255 127 "") (description 1 0 2 "B" 255 127 "")
      (definition 0 20 '() '((0 1 0) (0 1 1))) (data 0 1 2))))

(test "descriptions do not carry over to the next chained file"
  (let* ([first (fit-file (records describe (description 0 0 2 "A" 255 127 "")))]
         [second (fit-file (records (definition 0 20 '() '((0 1 0))) (data 0 5)))]
         [messages (message-list (call-with-bytevector-output-port
                                   (lambda (port) (put-bytevector port first) (put-bytevector port second))))])
    (check-equal? #f (fit-developer-field-name (car (fit-developer-fields (cadr messages)))))))

(test "the native field a description names"
  (let* ([m (cadr (read-one describe
                    (data 1 (pack #f '(uint8 0) '(uint8 0) '(uint8 2) '(string (8 "HR")) '(uint8 255)
                                  '(sint8 127) '(string (4 "")) '(uint16 20) '(uint8 3)))
                    (definition 0 20 '() '((0 1 0))) (data 0 150)))]
         [d (car (fit-developer-fields m))])
    (check (fit-developer-field? d))
    (check-equal? 20 (fit-developer-field-native-message d))
    (check-equal? 3 (fit-developer-field-native-field d))))

(test "big-endian, compressed and developer fields in one record"
  (let ([m (list-ref (read-one describe (description 0 0 #x86 "Big" 255 127 "")
                       (definition 0 20 '((253 uint32)))
                       (data 0 (pack #f '(uint32 1000000000)))
                       (definition 1 20 '((6 uint16) (69 uint8 2)) '((0 4 0)) #t)
                       (compressed 1 2 (pack #t '(uint16 2500) '(uint8 (10 20)) '(uint32 70000))))
             2)])
    (check-equal? 1000000002 (fit-raw-ref m 253))
    (check-equal? 2.5 (fit-ref m 'enhanced-speed))
    (check-equal? 2 (vector-length (fit-ref m 'left-power-phase)))
    (check-equal? 70000 (fit-developer-field-value (car (fit-developer-fields m))))))

(test "a description whose name is not a string has none"
  (check-equal? #f
    (fit-developer-field-name
      (car (fit-developer-fields
             (cadr (read-one (definition 1 206 '((0 uint8) (1 uint8) (2 uint8) (3 uint8 2)))
                             (data 1 0 0 2 7 8)
                             (definition 0 20 '() '((0 1 0))) (data 0 5))))))))

(test "a developer field of no size is left out"
  (check-equal? '(())
    (developer-views (definition 0 20 '() '((0 0 0))) (data 0))))

(test "a description of an unknown base type"
  (check-raises fit-error?
    (read-one describe (description 0 0 #x1f "X" 255 127 ""))))

(test "a definition without developer fields gives none"
  (check-equal? '(()) (developer-views (definition 0 20 '((3 uint8))) (data 0 1))))
