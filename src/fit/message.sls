#!chezscheme
(library (fit message)
  (export
    fit-message? fit-message-number fit-message-name
    fit-raw-fields fit-raw-ref fit-raw-type
    fit-ref fit-units fit-fields
    fit-developer-fields
    fit-developer-field? fit-developer-field-data-index fit-developer-field-number
    fit-developer-field-name fit-developer-field-units fit-developer-field-base-type
    fit-developer-field-raw-value fit-developer-field-value
    fit-developer-field-native-message fit-developer-field-native-field
    fit-epoch fit-semicircles->degrees

    base-type-count
    make-slot slot-offset
    make-developer-slot developer-slot-data-index developer-slot-number
    make-definition definition-number definition-big? definition-size definition-developers
    definition-timestamp
    definition-collects definition-accumulates?
    definition-generation definition-generation-set!
    definition-descriptions definition-descriptions-set!
    make-message
    message-description description-base-type
    make-accumulators message-collect! message-expand!)
  (import (chezscheme) (fit profile))

  (define base-names
    '#(enum sint8 uint8 sint16 uint16 sint32 uint32 string float32 float64
       uint8z uint16z uint32z byte sint64 uint64 uint64z))
  (define base-sizes '#(1 1 1 2 2 4 4 1 4 8 1 2 4 1 8 8 8))
  (define base-type-count (vector-length base-names))

  (define-syntax string-base (identifier-syntax 7))
  (define-syntax byte-base (identifier-syntax 13))

  (define (base-size base)
    (vector-ref base-sizes base))

  (define (read-element bytes pos base big?)
    (define-syntax unless-invalid
      (syntax-rules ()
        [(_ read invalid) (let ([x read]) (and (not (eqv? x invalid)) x))]))
    (define order (if big? (endianness big) (endianness little)))
    (case base
      [(0 2 13) (unless-invalid (bytevector-u8-ref bytes pos) #xff)]
      [(1) (unless-invalid (bytevector-s8-ref bytes pos) #x7f)]
      [(10) (unless-invalid (bytevector-u8-ref bytes pos) 0)]
      [(3) (unless-invalid (bytevector-s16-ref bytes pos order) #x7fff)]
      [(4) (unless-invalid (bytevector-u16-ref bytes pos order) #xffff)]
      [(11) (unless-invalid (bytevector-u16-ref bytes pos order) 0)]
      [(5) (unless-invalid (bytevector-s32-ref bytes pos order) #x7fffffff)]
      [(6) (unless-invalid (bytevector-u32-ref bytes pos order) #xffffffff)]
      [(12) (unless-invalid (bytevector-u32-ref bytes pos order) 0)]
      ;; The floats' invalid value is a NaN, so only its bits identify it.
      [(8) (and (not (= (bytevector-u32-ref bytes pos order) #xffffffff))
                (bytevector-ieee-single-ref bytes pos order))]
      [(9) (and (not (= (bytevector-u64-ref bytes pos order) #xffffffffffffffff))
                (bytevector-ieee-double-ref bytes pos order))]
      [(14) (unless-invalid (bytevector-s64-ref bytes pos order) #x7fffffffffffffff)]
      [(15) (unless-invalid (bytevector-u64-ref bytes pos order) #xffffffffffffffff)]
      [else (unless-invalid (bytevector-u64-ref bytes pos order) 0)]))

  (define (sub-bytevector bytes start end)
    (let ([out (make-bytevector (fx- end start))])
      (bytevector-copy! bytes start out 0 (fx- end start))
      out))

  (define (read-strings bytes pos size)
    (define end (fx+ pos size))
    (define (piece start stop)
      (and (fx< start stop) (utf8->string (sub-bytevector bytes start stop))))
    (define (without-padding pieces)
      (if (and (pair? pieces) (not (car pieces)))
          (without-padding (cdr pieces))
          (reverse pieces)))
    (let loop ([i pos] [start pos] [found '()])
      (cond
        [(fx= i end)
         (let ([pieces (without-padding (cons (piece start i) found))])
           (cond
             [(null? pieces) #f]
             [(null? (cdr pieces)) (car pieces)]
             [else (list->vector pieces)]))]
        [(fx= (bytevector-u8-ref bytes i) 0)
         (loop (fx+ i 1) (fx+ i 1) (cons (piece start i) found))]
        [else (loop (fx+ i 1) start found)])))

  (define (all-bytes? bytes start end value)
    (or (fx= start end)
        (and (fx= (bytevector-u8-ref bytes start) value)
             (all-bytes? bytes (fx+ start 1) end value))))

  ;; A size that is not a multiple of the base type's leaves the bytes as they
  ;; are: reading them as numbers would be a guess.
  (define (read-value bytes pos size base big?)
    (let ([width (base-size base)])
      (cond
        [(fx= base string-base) (read-strings bytes pos size)]
        [(fx= base byte-base)
         (and (not (all-bytes? bytes pos (fx+ pos size) #xff))
              (sub-bytevector bytes pos (fx+ pos size)))]
        [(fx= size width) (read-element bytes pos base big?)]
        [(fx= (fxmod size width) 0)
         (let* ([count (fxquotient size width)]
                [out (make-vector count)])
           (let loop ([i 0] [some? #f])
             (if (fx< i count)
                 (let ([x (read-element bytes (fx+ pos (fx* i width)) base big?)])
                   (vector-set! out i x)
                   (loop (fx+ i 1) (or some? (and x #t))))
                 (and some? out))))]
        [else
         (and (not (all-bytes? bytes pos (fx+ pos size) #xff))
              (sub-bytevector bytes pos (fx+ pos size)))])))

  (define-record-type slot
    (nongenerative)
    (sealed #t)
    (fields number base offset size (mutable info))
    (protocol
      (lambda (new)
        (lambda (number base offset size) (new number base offset size #f)))))

  (define-record-type developer-slot
    (nongenerative)
    (sealed #t)
    (fields data-index number offset size))

  (define-record-type definition
    (nongenerative)
    (sealed #t)
    (fields
      number big? slots by-number developers size
      type timestamp collects expandable produces accumulates?
      (mutable generation) (mutable descriptions))
    (protocol
      (lambda (new)
        (lambda (number big? slots developers accumulators)
          (let* ([type (message-type-of number)]
                 [size (let ([after (lambda (offset size total) (fxmax total (fx+ offset size)))])
                         (fxmax
                           (fold-left (lambda (total s) (after (slot-offset s) (slot-size s) total))
                             0 (vector->list slots))
                           (fold-left
                             (lambda (total s)
                               (after (developer-slot-offset s) (developer-slot-size s) total))
                             0 (vector->list developers))))]
                 ;; A search instead would cost a definition of 255 fields
                 ;; 255 steps for each field looked up.
                 [by-number (make-eqv-hashtable)]
                 ;; filter may call its predicate in any order, so it could
                 ;; keep the later of two slots that share a number.
                 [first-slots
                  (reverse
                    (fold-left
                      (lambda (out s)
                        (if (hashtable-contains? by-number (slot-number s))
                            out
                            (begin
                              (hashtable-set! by-number (slot-number s) s)
                              (cons s out))))
                      '() (vector->list slots)))])
            (when type
              (vector-for-each
                (lambda (s) (slot-info-set! s (message-type-field type (slot-number s))))
                slots))
            (let-values ([(expandable produces accumulates?) (expansion-plan type first-slots)])
              (new number big? slots by-number developers size type
                (find (lambda (s)
                        (and (eqv? (slot-number s) 253) (eqv? (slot-base s) 6) (eqv? (slot-size s) 4)))
                  first-slots)
                (if type
                    (fold-left
                      (lambda (out s)
                        (if (memv (slot-number s) (message-type-targets type))
                            (cons (cons s (accumulator-for accumulators number (slot-number s))) out)
                            out))
                      '() first-slots)
                    '())
                expandable produces accumulates? 0 #f)))))))

  ;; Every subfield's components count, as which one a record selects is only
  ;; known from its values.
  (define (expansion-plan type slots)
    (define (components-of info)
      (append (info-components info)
              (apply append (map info-components (info-subfields info)))))
    (if (not type)
        (values '() '() #f)
        (let ([expandable (filter (lambda (s) (and (slot-info s) (pair? (components-of (slot-info s)))))
                            slots)])
          (let loop ([pending (apply append (map (lambda (s) (components-of (slot-info s))) expandable))]
                     [produces '()]
                     [accumulates? #f])
            (if (null? pending)
                (values expandable produces accumulates?)
                (let* ([c (car pending)]
                       [number (component-number c)]
                       [accumulates? (or accumulates? (component-accumulate? c))])
                  (if (memv number produces)
                      (loop (cdr pending) produces accumulates?)
                      (loop (append (components-of (message-type-field type number)) (cdr pending))
                        (cons number produces)
                        accumulates?))))))))

  (define (definition-slot definition number)
    (hashtable-ref (definition-by-number definition) number #f))

  (define-record-type (message make-message fit-message?)
    (nongenerative)
    (sealed #t)
    (opaque #t)
    (fields
      definition bytes start
      (immutable timestamp message-timestamp-raw)
      developers
      (mutable expansions))
    (protocol
      (lambda (new)
        (lambda (definition bytes start timestamp developers)
          (new definition bytes start timestamp developers #f)))))

  (define (slot-raw m s)
    (read-value (message-bytes m) (fx+ (message-start m) (slot-offset s)) (slot-size s)
      (slot-base s) (definition-big? (message-definition m))))

  (define (raw-ref m number)
    (let ([s (definition-slot (message-definition m) number)])
      (cond
        [(and s (slot-raw m s))]
        [(eqv? number 253) (message-timestamp-raw m)]
        [else #f])))

  (define (message-info m number)
    (let ([type (definition-type (message-definition m))])
      (and type (message-type-field type number))))

  (define fit-epoch 631065600)

  (define (fit-semicircles->degrees x)
    (unless (real? x)
      (assertion-violation 'fit-semicircles->degrees "not a real number" x))
    (/ (* x 180.0) 2147483648.0))

  (define (scaled x scale offset)
    (if (and (eqv? scale 1) (eqv? offset 0))
        x
        (- (/ (inexact x) scale) offset)))

  ;; Times below #x10000000 count from the device's power-on, not from the
  ;; FIT epoch.
  (define (date x)
    (if (and (real? x) (>= x #x10000000))
        (+ x fit-epoch)
        x))

  (define (convert-element info x)
    (cond
      [(not (real? x)) x]
      [(info-date? info) (date x)]
      [(info-names info)
       => (lambda (names) (if (fixnum? x) (hashtable-ref names x x) x))]
      [else (scaled x (info-scale info) (info-offset info))]))

  ;; Devices write two elements to some fields the profile gives one value;
  ;; only the first has the profile's meaning.
  (define (convert info raw)
    (cond
      [(not (and info raw)) raw]
      [(vector? raw)
       (cond
         [(info-array? info)
          (vector-map (lambda (x) (and x (convert-element info x))) raw)]
         [(vector-ref raw 0) => (lambda (x) (convert-element info x))]
         [else #f])]
      [(string? raw) raw]
      [(bytevector? raw)
       ;; A writer may give a one-byte number the byte type.
       (if (and (fx= (bytevector-length raw) 1) (not (eq? (info-type info) 'byte)))
           (convert-element info (bytevector-u8-ref raw 0))
           raw)]
      [(not (info-array? info)) (convert-element info raw)]
      [else (vector (convert-element info raw))]))

  (define (select m info)
    ;; Only one integer can equal a reference's value, and reading an array
    ;; for each subfield of each field would copy it over and over.
    (define (value number)
      (let ([s (definition-slot (message-definition m) number)])
        (if (and s (not (fx= (slot-size s) (base-size (slot-base s)))))
            #f
            (raw-ref m number))))
    (or (and (pair? (info-subfields info))
             (find (lambda (sub)
                     (exists (lambda (reference) (eqv? (value (car reference)) (cdr reference)))
                       (info-references sub)))
               (info-subfields info)))
        info))

  ;; The last full value stays raw until a component needs it, as almost no
  ;; file has one and every record would otherwise pay for its scaling.
  (define-record-type accumulator
    (nongenerative)
    (sealed #t)
    (fields (mutable seed) (mutable info) (mutable total) (mutable last))
    (protocol
      (lambda (new)
        (lambda () (new #f #f #f 0)))))

  (define (make-accumulators)
    (make-eqv-hashtable))

  (define (accumulator-for accumulators message field)
    (let ([key (fx+ (fx* message 256) field)])
      (or (hashtable-ref accumulators key #f)
          (let ([a (make-accumulator)])
            (hashtable-set! accumulators key a)
            a))))

  (define (message-collect! m)
    (for-each
      (lambda (pair)
        (let* ([s (car pair)]
               [a (cdr pair)]
               [raw (slot-raw m s)]
               [x (if (vector? raw)
                      (let loop ([i (fx- (vector-length raw) 1)])
                        (and (fx>= i 0) (or (vector-ref raw i) (loop (fx- i 1)))))
                      raw)])
          ;; A float field could hold what has no whole number of units.
          (when (and (real? x) (< -1e18 x 1e18))
            (accumulator-seed-set! a x)
            (accumulator-info-set! a (slot-info s)))))
      (definition-collects (message-definition m))))

  ;; The device that packs a component cuts the rest off, so rounding up here
  ;; could put the total past the next component, which would then read as a
  ;; whole turn more.
  (define (seed-units seed info c)
    (exact
      (floor
        (* (+ (- (/ (exact seed) (exact (info-scale info))) (exact (info-offset info)))
              (exact (component-offset c)))
           (exact (component-scale c))))))

  (define (accumulate! accumulators m c x)
    (let ([a (accumulator-for accumulators (definition-number (message-definition m))
               (component-number c))]
          [mask (- (expt 2 (component-bits c)) 1)])
      (let ([seed (accumulator-seed a)])
        (when seed
          (let ([units (seed-units seed (accumulator-info a) c)])
            (accumulator-seed-set! a #f)
            (accumulator-total-set! a units)
            (accumulator-last-set! a (logand units mask)))))
      (let* ([total (accumulator-total a)]
             [total (if total (+ total (logand (- x (accumulator-last a)) mask)) x)])
        (accumulator-total-set! a total)
        (accumulator-last-set! a x)
        total)))

  ;; A float's or a string's bytes are not the bits a component was packed
  ;; into, so they expand to nothing.
  (define (slot-bits m s)
    (let ([raw (slot-raw m s)]
          [base (slot-base s)]
          [width (base-size (slot-base s))]
          [size (slot-size s)]
          [pos (fx+ (message-start m) (slot-offset s))]
          [bytes (message-bytes m)]
          [big? (definition-big? (message-definition m))])
      (cond
        [(or (not raw) (memv base '(7 8 9)) (not (fx= (fxmod size width) 0)))
         (values 0 0)]
        [else
         (let loop ([i (fx- size width)] [n 0])
           (if (fx< i 0)
               (values n (fx* size 8))
               (loop (fx- i width)
                 (logor (ash n (fx* width 8))
                   (bytevector-uint-ref bytes (fx+ pos i)
                     (if big? (endianness big) (endianness little))
                     width)))))])))

  (define-record-type expansion
    (nongenerative)
    (sealed #t)
    (fields number info (mutable value)))

  (define (expansion-of number expansions)
    (find (lambda (e) (fx= (expansion-number e) number)) expansions))

  ;; A field the file itself gives a value is not written over: the file's is
  ;; at least as precise as what a component holds.
  (define (expand-components m accumulators)
    (define definition (message-definition m))
    (define out '())
    (define (add! number info value)
      (set! out (cons (make-expansion number info value) out)))
    (define (components! components n width)
      (let loop ([components components] [position 0])
        (when (and (pair? components) (fx< position width))
          (let* ([c (car components)]
                 [end (fx+ position (component-bits c))]
                 [x (bitwise-bit-field n position (fxmin end width))])
            (write! c (if (and accumulators (component-accumulate? c))
                          (accumulate! accumulators m c x)
                          x))
            (loop (cdr components) end)))))
    (define (write! c x)
      (let* ([number (component-number c)]
             [info (message-type-field (definition-type definition) number)]
             [direct (definition-slot definition number)]
             [value (scaled x (component-scale c) (component-offset c))])
        (unless (and direct (slot-raw m direct))
          (cond
            [(info-array? info)
             (let ([e (expansion-of number out)]
                   [value (if (eqv? (info-scale info) 1) value (inexact value))])
               (if e
                   (expansion-value-set! e (cons value (expansion-value e)))
                   (add! number info (list value))))]
            [(not (expansion-of number out))
             (let ([raw (exact (round (* (+ value (info-offset info)) (info-scale info))))]
                   [reading (select m info)])
               (add! number reading
                 (cond
                   [(not (eq? reading info)) (convert-element reading raw)]
                   [(or (info-names info) (info-date? info))
                    (convert-element info raw)]
                   [(eqv? (info-scale info) 1) value]
                   [else (inexact value)]))
               (let ([nested (info-components reading)])
                 (when (pair? nested)
                   (components! nested raw (fold-left fx+ 0 (map component-bits nested))))))]))))
    (for-each
      (lambda (s)
        (let ([components (info-components (select m (slot-info s)))])
          (when (pair? components)
            (let-values ([(n width) (slot-bits m s)])
              (components! components n width)))))
      (definition-expandable definition))
    (for-each
      (lambda (e)
        (when (info-array? (expansion-info e))
          ;; fit-ref hands the cached vector itself to callers.
          (expansion-value-set! e
            (vector->immutable-vector (list->vector (reverse (expansion-value e)))))))
      out)
    (reverse! out))

  ;; Accumulated components depend on the records before, so they cannot wait
  ;; until first asked for, as the others do.
  (define (message-expand! m accumulators)
    (message-expansions-set! m (expand-components m accumulators)))

  (define (expansions m)
    (or (message-expansions m)
        (let ([x (expand-components m #f)])
          (message-expansions-set! m x)
          x)))

  (define-record-type description
    (nongenerative)
    (sealed #t)
    (fields name units base-type scale offset native-message native-field))

  (define (message-description m)
    (define (number field limit)
      (let ([x (raw-ref m field)])
        (and (fixnum? x) (fx<= 0 x limit) x)))
    (define (text field)
      (let* ([x (raw-ref m field)]
             [x (if (vector? x) (vector-ref x 0) x)])
        (and (string? x) (string->immutable-string x))))
    (let ([data-index (number 0 255)]
          [field (number 1 255)]
          [base (number 2 255)])
      (if (and data-index field)
          (values (fx+ (fx* data-index 256) field)
            (make-description (text 3) (text 8) base (number 6 255)
              (let ([x (raw-ref m 7)]) (and (fixnum? x) x))
              (number 14 65535) (number 15 255)))
          (values #f #f))))

  (define-record-type (developer-field make-developer-field fit-developer-field?)
    (nongenerative)
    (sealed #t)
    (opaque #t)
    (fields
      (immutable data-index fit-developer-field-data-index)
      (immutable number fit-developer-field-number)
      (immutable name fit-developer-field-name)
      (immutable units fit-developer-field-units)
      (immutable base-type fit-developer-field-base-type)
      (immutable raw-value fit-developer-field-raw-value)
      (immutable value fit-developer-field-value)
      (immutable native-message fit-developer-field-native-message)
      (immutable native-field fit-developer-field-native-field)))

  (define (developer-scaled raw scale offset)
    (define (one x)
      (if (real? x)
          (scaled x (if (and scale (fx> scale 0)) scale 1) (or offset 0))
          x))
    (if (vector? raw)
        (vector-map (lambda (x) (and x (one x))) raw)
        (one raw)))

  (define (developer-field-of m s d)
    (let* ([pos (fx+ (message-start m) (developer-slot-offset s))]
           [size (developer-slot-size s)]
           [base (and d (description-base-type d))]
           [raw (if base
                    (read-value (message-bytes m) pos size (fxlogand base #x1f)
                      (definition-big? (message-definition m)))
                    (sub-bytevector (message-bytes m) pos (fx+ pos size)))])
      (make-developer-field (developer-slot-data-index s) (developer-slot-number s)
        (and d (description-name d))
        (and d (description-units d))
        (vector-ref base-names (if base (fxlogand base #x1f) byte-base))
        raw
        (if d (developer-scaled raw (description-scale d) (description-offset d)) raw)
        (and d (description-native-message d))
        (and d (description-native-field d)))))

  (define (check-message who m)
    (unless (fit-message? m)
      (assertion-violation who "not a FIT message" m)))

  (define (check-field-number who number)
    (unless (and (fixnum? number) (fx<= 0 number 255))
      (assertion-violation who "not a field number" number)))

  (define (fit-message-number m)
    (check-message 'fit-message-number m)
    (definition-number (message-definition m)))

  (define (fit-message-name m)
    (check-message 'fit-message-name m)
    (let ([type (definition-type (message-definition m))])
      (and type (message-type-name type))))

  (define (fit-raw-ref m number)
    (check-message 'fit-raw-ref m)
    (check-field-number 'fit-raw-ref number)
    (raw-ref m number))

  (define (fit-raw-type m number)
    (check-message 'fit-raw-type m)
    (check-field-number 'fit-raw-type number)
    (let ([s (definition-slot (message-definition m) number)])
      (cond
        [s (vector-ref base-names (slot-base s))]
        [(and (eqv? number 253) (message-timestamp-raw m)) 'uint32]
        [else #f])))

  (define (fit-raw-fields m)
    (check-message 'fit-raw-fields m)
    (let ([fields (map (lambda (s) (cons (slot-number s) (slot-raw m s)))
                    (vector->list (definition-slots (message-definition m))))]
          [timestamp (message-timestamp-raw m)])
      (if timestamp
          (cons (cons 253 timestamp) fields)
          fields)))

  (define (resolve who m key)
    (cond
      [(symbol? key)
       (let* ([type (definition-type (message-definition m))]
              [ref (and type (message-type-name-ref type key))])
         (cond
           [ref (values (car ref) (cdr ref))]
           [(eq? key 'timestamp) (values 253 #f)]
           [else (values #f #f)]))]
      [else
       (check-field-number who key)
       (values key #f)]))

  (define (field-value m number subfield)
    (define (wanted? reading)
      (or (not subfield) (and reading (eq? (info-name reading) subfield))))
    (let* ([slot (and number (definition-slot (message-definition m) number))]
           [raw (cond
                  [(and slot (slot-raw m slot))]
                  [(eqv? number 253) (message-timestamp-raw m)]
                  [else #f])]
           [info (cond
                   [slot (slot-info slot)]
                   [number (message-info m number)]
                   [else #f])]
           [reading (and raw info (select m info))])
      (cond
        [raw
         (cond
           [(not (wanted? reading)) (values #f #f)]
           [reading (let ([value (convert reading raw)])
                      (values (and value reading) value))]
           ;; A message the table gives no field 253 still holds a time there.
           [(eqv? number 253) (values #f (if (fixnum? raw) (date raw) raw))]
           [else (values #f raw)])]
        [(and number (memv number (definition-produces (message-definition m)))
              (expansion-of number (expansions m)))
         => (lambda (e)
              (if (wanted? (expansion-info e))
                  (values (expansion-info e) (expansion-value e))
                  (values #f #f)))]
        [else (values #f #f)])))

  (define (lookup who m key)
    (check-message who m)
    (let*-values ([(number subfield) (resolve who m key)]
                  [(reading value) (field-value m number subfield)])
      ;; set and course_point give the name timestamp to another field, but
      ;; a file may hold 253 alone, as a compressed header does.
      (if (and (not value) (eq? key 'timestamp) (not (eqv? number 253)))
          (field-value m 253 #f)
          (values reading value))))

  ;; One name never stands for two fields: where another field is the
  ;; timestamp, 253 keeps its number.
  (define (timestamp-name m)
    (let*-values ([(type) (definition-type (message-definition m))]
                  [(ref) (and type (message-type-name-ref type 'timestamp))]
                  [(reading value)
                   (if (and ref (not (eqv? (car ref) 253)))
                       (field-value m (car ref) #f)
                       (values #f #f))])
      (if value 253 'timestamp)))

  (define (fit-ref m key)
    (let-values ([(reading value) (lookup 'fit-ref m key)])
      value))

  (define (fit-units m key)
    (let-values ([(reading value) (lookup 'fit-units m key)])
      (and reading (info-units reading))))

  (define (fit-fields m)
    (check-message 'fit-fields m)
    (let* ([definition (message-definition m)]
           [slots (definition-slots definition)]
           [timestamp (message-timestamp-raw m)]
           [expanded
            (if (null? (definition-produces definition))
                '()
                (map (lambda (e) (cons (info-name (expansion-info e)) (expansion-value e)))
                  (expansions m)))])
      (let loop ([i (fx- (vector-length slots) 1)] [out expanded])
        (if (fx< i 0)
            (if timestamp
                (cons (cons (timestamp-name m) (date timestamp)) out)
                out)
            (let* ([s (vector-ref slots i)]
                   [raw (slot-raw m s)]
                   [info (slot-info s)])
              (loop (fx- i 1)
                (cond
                  [(not raw) out]
                  [info (let* ([reading (select m info)]
                               [value (convert reading raw)])
                          (if value
                              (cons (cons (info-name reading) value) out)
                              out))]
                  [(eqv? (slot-number s) 253)
                   (cons (cons (timestamp-name m) (if (fixnum? raw) (date raw) raw)) out)]
                  [else (cons (cons (slot-number s) raw) out)])))))))

  (define (fit-developer-fields m)
    (check-message 'fit-developer-fields m)
    (let ([slots (definition-developers (message-definition m))]
          [descriptions (message-developers m)])
      (let loop ([i (fx- (vector-length slots) 1)] [out '()])
        (if (fx< i 0)
            out
            (loop (fx- i 1)
              (cons (developer-field-of m (vector-ref slots i) (vector-ref descriptions i))
                out)))))))
