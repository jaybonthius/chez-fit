#!chezscheme
(import (chezscheme) (test) (encoder) (fit))

(define (le value size)
  (let ([out (make-bytevector size)])
    (bytevector-uint-set! out 0 value (endianness little) size)
    out))

;; compressed_speed_distance: 12 bits of speed, then 12 of distance.
(define (speed+distance speed distance)
  (le (logor speed (ash distance 12)) 3))

(define (message global fields . content)
  (car (read-one (definition 0 global fields) (apply data 0 content))))

(test "speed and altitude also give their enhanced fields"
  (let ([m (message 20 '((6 uint16) (2 uint16)) (pack #f '(uint16 2500) '(uint16 3000)))])
    (check-equal? '((speed . 2.5) (altitude . 100.0) (enhanced-speed . 2.5) (enhanced-altitude . 100.0))
      (fit-fields m))
    (check-equal? 2.5 (fit-ref m 'enhanced-speed))
    (check-equal? 100.0 (fit-ref m 78))
    (check-equal? "m" (fit-units m 'enhanced-altitude))
    (check-equal? #f (fit-raw-ref m 73))
    (check-equal? #f (fit-raw-type m 73))))

(test "a value the file gives is not written over"
  (let ([m (message 20 '((6 uint16) (73 uint32)) (pack #f '(uint16 2500) '(uint32 3000)))])
    (check-equal? 3.0 (fit-ref m 'enhanced-speed))
    (check-equal? '((speed . 2.5) (enhanced-speed . 3.0)) (fit-fields m))))

(test "a field given twice expands from the first"
  (let ([m (message 20 '((6 uint16) (3 uint8) (6 uint16))
             (pack #f '(uint16 2500) '(uint8 1) '(uint16 3000)))])
    (check-equal? 2.5 (fit-ref m 'enhanced-speed))))

(test "a field the file holds but leaves invalid is filled"
  (let ([m (message 20 '((6 uint16) (73 uint32)) (pack #f '(uint16 2500) '(uint32 #xffffffff)))])
    (check-equal? 2.5 (fit-ref m 'enhanced-speed))
    (check-equal? #f (fit-raw-ref m 73))
    (check-equal? '((speed . 2.5) (enhanced-speed . 2.5)) (fit-fields m))))

(test "an invalid field expands to nothing"
  (let ([m (message 20 '((6 uint16) (8 byte 3)) (pack #f '(uint16 #xffff) '(byte (255 255 255))))])
    (check-equal? '() (fit-fields m))
    (check-equal? #f (fit-ref m 'enhanced-speed))))

(test "bits past a field's components are ignored"
  (let ([m (message 20 '((6 uint32)) (pack #f '(uint32 70000)))])
    (check-equal? 70.0 (fit-ref m 'speed))
    (check-equal? 4.464 (fit-ref m 'enhanced-speed))))

(test "a field that runs out of bits gives its components what it has"
  (let ([m (message 21 '((0 enum) (3 uint16)) (pack #f '(enum 42) '(uint16 #x180b)))])
    (check-equal? 11 (fit-ref m 'rear-gear-num))
    (check-equal? 24 (fit-ref m 'rear-gear))
    (check-equal? #f (fit-ref m 'front-gear-num))))

(test "a source of several elements gives its first"
  (check-equal? 1.0 (fit-ref (message 20 '((6 uint16 2)) (pack #f '(uint16 (1000 2000)))) 'enhanced-speed)))

(test "a float or a string has no bits for components"
  (check-equal? #f (fit-ref (message 20 '((6 float32)) (pack #f '(float32 2.5))) 'enhanced-speed))
  (check-equal? #f (fit-ref (message 20 '((6 string 3)) (pack #f '(string (3 "ab")))) 'enhanced-speed)))

(test "compressed speed and distance, through speed to enhanced speed"
  (let ([m (message 20 '((8 byte 3)) (speed+distance 317 160))])
    (check-equal? 3.17 (fit-ref m 'speed))
    (check-equal? 3.17 (fit-ref m 'enhanced-speed))
    (check-equal? 10.0 (fit-ref m 'distance))
    (check-equal? "m/s" (fit-units m 'speed)))
  ;; Standing still does not lose the distance.
  (let ([m (message 20 '((8 byte 3)) (speed+distance 0 160))])
    (check-equal? 0.0 (fit-ref m 'speed))
    (check-equal? 10.0 (fit-ref m 'distance))))

(define (field-of name messages)
  (map (lambda (m) (fit-ref m name)) messages))

(test "accumulated distance goes on past its 12 bits"
  (let ([messages (read-one (definition 0 20 '((8 byte 3)))
                            (data 0 (speed+distance 100 4000))
                            (data 0 (speed+distance 100 100))
                            (data 0 (speed+distance 100 100))
                            (data 0 (speed+distance 100 50)))])
    (check-equal? '(250.0 262.25 262.25 515.125) (field-of 'distance messages))))

(test "accumulation starts from the last full value, in the component's units"
  (let ([messages (read-one (definition 0 20 '((5 uint32)))
                            (data 0 (pack #f '(uint32 100000)))     ; 1000 m
                            (definition 1 20 '((8 byte 3)))
                            (data 1 (speed+distance 100 3728))      ; 1001 m in 1/16 m
                            (data 1 (speed+distance 100 3744))
                            (data 0 (pack #f '(uint32 500000)))
                            (data 1 (speed+distance 100 2192)))])
    (check-equal? '(1000.0 1001.0 1002.0 5000.0 5001.0) (field-of 'distance messages))))

(test "a total does not jump a turn when the full value falls between two counts"
  ;; 1000.04 m is 16000.64 sixteenths, which the device that wrote 16000 cut off.
  (let ([messages (read-one (definition 0 20 '((5 uint32)))
                            (data 0 (pack #f '(uint32 100004)))
                            (definition 1 20 '((8 byte 3)))
                            (data 1 (speed+distance 100 (mod 16000 4096)))
                            (data 1 (speed+distance 100 (mod 16016 4096))))])
    (check-equal? '(1000.04 1000.0 1001.0) (field-of 'distance messages))))

(test "cycles add up to total cycles"
  (let ([messages (read-one (definition 0 20 '((18 uint8)))
                            (data 0 250) (data 0 4) (data 0 4) (data 0 3))])
    (check-equal? '(250 260 260 515) (field-of 'total-cycles messages))))

(test "accumulation starts again in each chained file"
  (let ([file (fit-file (records (definition 0 20 '((18 uint8))) (data 0 250) (data 0 4)))])
    (check-equal? '(250 260 250 260)
      (field-of 'total-cycles
        (message-list (call-with-bytevector-output-port
                        (lambda (port) (put-bytevector port file) (put-bytevector port file))))))))

(test "compressed accumulated power"
  (let ([messages (read-one (definition 0 20 '((28 uint16)))
                            (data 0 (pack #f '(uint16 65000)))
                            (data 0 (pack #f '(uint16 100))))])
    (check-equal? '(65000 65636) (field-of 'accumulated-power messages))))

(test "a subfield's components: a gear change"
  (let ([m (message 21 '((0 enum) (3 uint32)) (pack #f '(enum 42)) (bytevector 11 24 2 50))])
    (check-equal? 'front-gear-change (fit-ref m 'event))
    (check-equal? 11 (fit-ref m 'rear-gear-num))
    (check-equal? 24 (fit-ref m 'rear-gear))
    (check-equal? 2 (fit-ref m 'front-gear-num))
    (check-equal? 50 (fit-ref m 'front-gear))
    (check-equal? #x3202180b (fit-ref m 'gear-change-data))))

(test "an expanded field takes its subfield's reading"
  (let ([m (message 21 '((0 enum) (2 uint16)) (pack #f '(enum 11) '(uint16 3700)))])
    (check-equal? 3700 (fit-ref m 'data16))
    (check-equal? 3.7 (fit-ref m 'battery-level))
    (check-equal? "V" (fit-units m 'data))))

(test "heart rate event timestamps, several to a field, from the last full one"
  (let ([messages (read-one (definition 0 132 '((9 uint32)))
                            (data 0 (pack #f '(uint32 102400)))     ; 100 s in 1/1024 s
                            (definition 1 132 '((10 byte 3)))
                            (data 1 (le (logor 512 (ash 1024 12)) 3))
                            (data 1 (le (logor 1536 (ash 2048 12)) 3)))])
    (check-equal? '(#(100.0) #(100.5 101.0) #(101.5 102.0)) (field-of 'event-timestamp messages))
    (check-equal? #f (fit-ref (car messages) 'event-timestamp-12))
    (check-equal? "s" (fit-units (cadr messages) 'event-timestamp))))

(test "a big-endian source expands by its value"
  (let ([m (car (read-one (definition 0 20 '((6 uint16)) '() #t)
                          (data 0 (pack #t '(uint16 2500)))))])
    (check-equal? 2.5 (fit-ref m 'enhanced-speed))))

(test "a full value no count of units can hold does not start a total"
  (for-each
    (lambda (distance)
      (let ([messages (read-one (definition 0 20 '((5 float64)))
                                (data 0 (pack #f (list 'float64 distance)))
                                (definition 1 20 '((8 byte 3)))
                                (data 1 (speed+distance 100 160)))])
        (check-equal? 10.0 (fit-ref (cadr messages) 'distance))))
    (list 1e300 +inf.0 +nan.0)))
