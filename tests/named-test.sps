#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

;; A message of the given fields, each (number type value) or
;; (number type count value).
(define (message global . fields)
  (define (field-spec f)
    (if (null? (cdddr f)) (list (car f) (cadr f)) (list (car f) (cadr f) (caddr f))))
  (car (read-one (definition 0 global (map field-spec fields))
                 (data 0 (apply pack #f
                           (map (lambda (f) (list (cadr f) (if (null? (cdddr f)) (caddr f) (cadddr f))))
                             fields))))))

(test "message and field names, and fields the profile does not know"
  (let ([m (message 20 '(3 uint8 150) '(200 uint16 7))])
    (check-equal? 'record (fit-message-name m))
    (check-equal? '((heart-rate . 150) (200 . 7)) (fit-fields m))
    (check-equal? 150 (fit-ref m 'heart-rate))
    (check-equal? 150 (fit-ref m 3))
    (check-equal? 7 (fit-ref m 200))
    (check-equal? #f (fit-ref m 'no-such-field))
    (check-equal? #f (fit-ref m 'power))))

(test "invalid fields are absent from the named level"
  (let ([m (message 20 '(3 uint8 #xff) '(5 uint32 #xffffffff) '(200 uint16 #xffff))])
    (check-equal? '() (fit-fields m))
    (check-equal? #f (fit-ref m 'heart-rate))
    (check-equal? #f (fit-units m 'heart-rate))
    (check-equal? '((3 . #f) (5 . #f) (200 . #f)) (fit-raw-fields m))))

(test "scale and offset give a flonum, and none leaves an exact integer"
  (let ([m (message 20 '(5 uint32 123456) '(3 uint8 150) '(78 uint32 12345) '(9 sint16 -250)
             '(0 sint32 -536870912))])
    (check-equal? 1234.56 (fit-ref m 'distance))
    (check-equal? "m" (fit-units m 'distance))
    (check-equal? 150 (fit-ref m 'heart-rate))
    (check-equal? "bpm" (fit-units m 'heart-rate))
    (check-equal? (- (/ 12345.0 5) 500) (fit-ref m 'enhanced-altitude))
    (check-equal? -2.5 (fit-ref m 'grade))
    (check-equal? -536870912 (fit-ref m 'position-lat))
    (check-equal? "semicircles" (fit-units m 'position-lat))
    (check-equal? -45.0 (fit-semicircles->degrees (fit-ref m 'position-lat)))))

(test "an array is a vector, even of one element, with its scale"
  (let ([m (message 78 '(0 uint16 3 (800 #xffff 1500)))])
    (check-equal? 'hrv (fit-message-name m))
    (check-equal? '#(0.8 #f 1.5) (fit-ref m 'time)))
  (check-equal? '#(0.8) (fit-ref (message 78 '(0 uint16 800)) 'time)))

(test "a field with more elements than the profile gives it is its first"
  (let ([m (message 20 '(73 uint32 2 (1000 2000)))])
    (check-equal? 1.0 (fit-ref m 'enhanced-speed))
    (check-equal? '((enhanced-speed . 1.0)) (fit-fields m))
    (check-equal? '#(1000 2000) (fit-raw-ref m 73)))
  (let ([m (message 20 '(73 uint32 2 (#xffffffff 2000)))])
    (check-equal? #f (fit-ref m 'enhanced-speed))
    (check-equal? #f (fit-units m 'enhanced-speed))
    (check-equal? '() (fit-fields m))))

(test "a field the profile does not know keeps every element"
  (check-equal? '#(1 2) (fit-ref (message 20 '(200 uint16 2 (1 2))) 200)))

(test "a one-byte number written as a byte"
  (check-equal? 150 (fit-ref (message 20 '(3 byte 150)) 'heart-rate))
  (check-equal? #vu8(150) (fit-raw-ref (message 20 '(3 byte 150)) 3))
  (check-equal? #vu8(9) (fit-ref (message 207 '(1 byte 9)) 'application-id)))

(test "enum values are symbols, and unknown ones stay numbers"
  (let ([m (message 18 '(5 enum 1) '(6 enum 1))])
    (check-equal? 'running (fit-ref m 'sport))
    (check-equal? 'treadmill (fit-ref m 'sub-sport))
    (check-equal? 1 (fit-raw-ref m 5)))
  (check-equal? 199 (fit-ref (message 18 '(5 enum 199)) 'sport))
  (check-equal? 'activity (fit-ref (message 0 '(0 enum 4)) 'type)))

(test "date_time fields are Unix seconds, in UTC and in local time"
  (let ([m (message 34 '(253 uint32 1000000000) '(5 uint32 999974800))])
    (check-equal? 1631065600 (fit-ref m 'timestamp))
    (check-equal? 1631040400 (fit-ref m 'local-timestamp))
    (check-equal? -25200 (- (fit-ref m 'local-timestamp) (fit-ref m 'timestamp))))
  (check-equal? 631065600 fit-epoch))

(test "a time below #x10000000 counts from power-on and is left as it is"
  (check-equal? 12345 (fit-ref (message 20 '(253 uint32 12345)) 'timestamp))
  (check-equal? #x0fffffff (fit-ref (message 20 '(253 uint32 #x0fffffff)) 'timestamp))
  (check-equal? (+ #x10000000 fit-epoch) (fit-ref (message 20 '(253 uint32 #x10000000)) 'timestamp)))

(test "field 253 is the timestamp in a message the profile does not know"
  (let ([m (message #xff00 '(253 uint32 1000000000))])
    (check-equal? 1631065600 (fit-ref m 'timestamp))
    (check-equal? '((timestamp . 1631065600)) (fit-fields m))
    (check-equal? 1000000000 (fit-raw-ref m 253))))

(test "booleans are the symbols false and true"
  (check-equal? 'false (fit-ref (message 2 '(36 enum 0)) 'activity-tracker-enabled))
  (check-equal? 'true (fit-ref (message 2 '(36 enum 1)) 'activity-tracker-enabled))
  (check-equal? '() (fit-fields (message 2 '(36 enum 255))))
  (check-equal? 'false (fit-ref (message 32 '(8 enum 0)) 'favorite)))

;; set and course_point give the name timestamp to field 254 and field 1.
(test "timestamp is field 253 where the field the profile gives the name is absent"
  (for-each
    (lambda (global own)
      (let ([m (message global '(253 uint32 1000000000))])
        (check-equal? 1631065600 (fit-ref m 'timestamp))
        (check-equal? '((timestamp . 1631065600)) (fit-fields m)))
      (let ([m (message global '(253 uint32 1000000000) (list own 'uint32 #xffffffff))])
        (check-equal? 1631065600 (fit-ref m 'timestamp))
        (check-equal? '((timestamp . 1631065600)) (fit-fields m))))
    '(225 32)
    '(254 1)))

(test "where both are there, timestamp is the profile's field and 253 keeps its number"
  (for-each
    (lambda (global own)
      (let ([m (message global '(253 uint32 1000000000) (list own 'uint32 1000000100))])
        (check-equal? 1631065700 (fit-ref m 'timestamp))
        (check-equal? 1631065600 (fit-ref m 253))
        (check-equal? '((253 . 1631065600) (timestamp . 1631065700)) (fit-fields m))))
    '(225 32)
    '(254 1)))

(test "a compressed header's time is found by name in a set message"
  (let ([messages (read-one (definition 0 20 '((253 uint32)))
                            (data 0 (pack #f '(uint32 1000000000)))
                            (definition 1 225 '((254 uint32)))
                            (compressed 1 2 (pack #f '(uint32 #xffffffff)))
                            (compressed 1 3 (pack #f '(uint32 1000000100))))])
    (check-equal? 1631065602 (fit-ref (cadr messages) 'timestamp))
    (check-equal? '((timestamp . 1631065602)) (fit-fields (cadr messages)))
    (check-equal? 1631065700 (fit-ref (caddr messages) 'timestamp))
    (check-equal? '((253 . 1631065603) (timestamp . 1631065700)) (fit-fields (caddr messages)))))

(test "a subfield is chosen by the field it refers to"
  (let ([m (message 21 '(0 enum 0) '(3 uint32 1))])   ; event: timer
    (check-equal? 'timer (fit-ref m 'event))
    (check-equal? 'auto (fit-ref m 'timer-trigger))
    (check-equal? 'auto (fit-ref m 'data))
    (check-equal? '((event . timer) (timer-trigger . auto)) (fit-fields m))
    (check-equal? #f (fit-ref m 'battery-level)))
  (let ([m (message 21 '(0 enum 11) '(3 uint32 3700))])   ; event: battery
    (check-equal? 3.7 (fit-ref m 'battery-level))
    (check-equal? 3.7 (fit-ref m 'data))
    (check-equal? "V" (fit-units m 'data))
    (check-equal? #f (fit-ref m 'timer-trigger)))
  (check-equal? 1 (fit-ref (message 21 '(0 enum 99) '(3 uint32 1)) 'data))
  (check-equal? #f (fit-ref (message 21 '(3 uint32 1)) 'timer-trigger)))

(test "a reference field that holds several values chooses no subfield"
  (let ([m (message 21 '(0 enum 2 (11 11)) '(3 uint32 3700))])
    (check-equal? 3700 (fit-ref m 'data))
    (check-equal? #f (fit-ref m 'battery-level))))

(test "strings handed to callers cannot be changed"
  (check (immutable-string? (fit-units (message 20 '(3 uint8 1)) 'heart-rate))))

(test "a subfield changes a name by the sport or the manufacturer"
  (let ([running (message 18 '(5 enum 1) '(10 uint32 800) '(18 uint8 85))]
        [cycling (message 18 '(5 enum 2) '(10 uint32 800) '(18 uint8 85))])
    (check-equal? 800 (fit-ref running 'total-strides))
    (check-equal? 800 (fit-ref running 'total-cycles))
    (check-equal? 85 (fit-ref running 'avg-running-cadence))
    (check-equal? #f (fit-ref cycling 'total-strides))
    (check-equal? 800 (fit-ref cycling 'total-cycles))
    (check-equal? 85 (fit-ref cycling 'avg-cadence)))
  (check-equal? 'fr945 (fit-ref (message 23 '(2 uint16 1) '(4 uint16 3113)) 'garmin-product))
  (check-equal? 3113 (fit-ref (message 23 '(2 uint16 123) '(4 uint16 3113)) 'product))
  (check-equal? 'garmin (fit-ref (message 23 '(2 uint16 1)) 'manufacturer)))

(test "a string field of the profile takes its first string"
  (check-equal? "Watch" (fit-ref (message 0 '(8 string 12 (12 "Watch" "x"))) 'product-name))
  (check-equal? #f (fit-ref (message 0 '(8 string 8 (8 "" "x"))) 'product-name))
  (check-equal? '#("a" "b") (fit-ref (message 206 '(3 string 8 (8 "a" "b"))) 'field-name))
  (check-equal? "SpO2" (fit-ref (message 206 '(3 string 8 (8 "SpO2"))) 'field-name)))

(test "a type the profile and the file disagree on keeps the file's value"
  (check-equal? "abc" (fit-ref (message 20 '(5 string 4 (4 "abc"))) 'distance))
  (check-equal? 1.5 (fit-ref (message 20 '(5 float32 150.0)) 'distance)))
