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

    ;; For (fit), which frames the records.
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

  ;;; Base types

  ;; Indexed by base type number.
  (define base-names
    '#(enum sint8 uint8 sint16 uint16 sint32 uint32 string float32 float64
       uint8z uint16z uint32z byte sint64 uint64 uint64z))
  (define base-sizes '#(1 1 1 2 2 4 4 1 4 8 1 2 4 1 8 8 8))
  (define base-type-count (vector-length base-names))

  (define-syntax string-base (identifier-syntax 7))
  (define-syntax byte-base (identifier-syntax 13))

  (define (base-size base)
    (vector-ref base-sizes base))

  ;; One element of a base type other than string, or #f when it holds the
  ;; type's invalid value.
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

  ;; The NUL-terminated UTF-8 strings of a string field: #f for none, a
  ;; string for one, a vector for several, with #f for an empty one.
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

  ;; A field's value as the file holds it. A size that is not a multiple of
  ;; the base type's leaves the bytes as they are, as reading them as numbers
  ;; would be a guess.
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

  ;;; Definitions

  ;; A field of a definition: offset counts from the start of the record's
  ;; content.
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
      number big? slots developers size
      type                    ; the message type the profile gives, or #f
      timestamp               ; the slot that holds a uint32 field 253, or #f
      collects                ; (slot . accumulator) for fields components add to
      expandable              ; slots that may hold components
      produces                ; field numbers those components may write
      accumulates?
      (mutable generation)    ; of the field descriptions that descriptions holds
      (mutable descriptions))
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
                 [first-slots
                  (let ([seen (make-eqv-hashtable)])
                    (filter (lambda (s)
                              (and (not (hashtable-contains? seen (slot-number s)))
                                   (begin (hashtable-set! seen (slot-number s) #t) #t)))
                      (vector->list slots)))])
            (when type
              (vector-for-each
                (lambda (s) (slot-info-set! s (message-type-field type (slot-number s))))
                slots))
            (let-values ([(expandable produces accumulates?) (expansion-plan type first-slots)])
              (new number big? slots developers size
      type                    ; the message type the profile gives, or #f
                (find (lambda (s)
                        (and (eqv? (slot-number s) 253) (eqv? (slot-base s) 6) (eqv? (slot-size s) 4)))
                  first-slots)
                (if type
                    (fold-left
                      (lambda (out s)
                        (if (memv (slot-number s) (message-type-targets type))
                            (cons (cons s (accumulator accumulators number (slot-number s))) out)
                            out))
                      '() first-slots)
                    '())
                expandable produces accumulates? 0 #f)))))))

  ;; What the components of a definition's fields can write, followed through
  ;; the fields they write to, whichever subfield each record selects.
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
    (let ([slots (definition-slots definition)])
      (let loop ([i 0])
        (and (fx< i (vector-length slots))
             (let ([s (vector-ref slots i)])
               (if (fx= (slot-number s) number) s (loop (fx+ i 1))))))))

  ;;; Messages

  (define-record-type (message make-message fit-message?)
    (nongenerative)
    (sealed #t)
    (fields
      definition bytes start
      (immutable timestamp message-timestamp-raw)  ; from a compressed header, or #f
      developers                                   ; a description or #f per developer slot
      (mutable expansions))
    (protocol
      (lambda (new)
        (lambda (definition bytes start timestamp developers)
          (new definition bytes start timestamp developers #f)))))

  (define (slot-raw m s)
    (read-value (message-bytes m) (fx+ (message-start m) (slot-offset s)) (slot-size s)
      (slot-base s) (definition-big? (message-definition m))))

  ;; The raw value of a field the record holds, or #f.
  (define (raw-ref m number)
    (let ([s (definition-slot (message-definition m) number)])
      (cond
        [(and s (slot-raw m s))]
        [(eqv? number 253) (message-timestamp-raw m)]
        [else #f])))

  (define (message-info m number)
    (let ([type (definition-type (message-definition m))])
      (and type (message-type-field type number))))

  ;;; Readings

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
    (if (and (fixnum? x) (fx>= x #x10000000))
        (fx+ x fit-epoch)
        x))

  (define (convert-element info x)
    (cond
      [(not (real? x)) x]
      [(memq (info-type info) '(date-time local-date-time)) (date x)]
      [(type-names (info-type info))
       => (lambda (names) (if (fixnum? x) (hashtable-ref names x x) x))]
      [else (scaled x (info-scale info) (info-offset info))]))

  ;; A raw value as its reading gives it; without one it stands. A field the
  ;; profile gives one value is its first element, which is what Garmin's
  ;; profile defines of a longer one.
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

  ;; The reading of a field in this record: a subfield's when a field it
  ;; refers to has the value the subfield asks for.
  (define (select m info)
    (or (and (pair? (info-subfields info))
             (find (lambda (sub)
                     (exists (lambda (reference)
                               (eqv? (raw-ref m (car reference)) (cdr reference)))
                       (info-references sub)))
               (info-subfields info)))
        info))

  ;;; Components

  ;; The state of a field that components add to is #(seed info units last):
  ;; seed is the raw value of the last full field and info its reading, until a
  ;; component starts from them; units is the total in the component's own
  ;; units, or #f before the first.
  (define (make-accumulators)
    (make-eqv-hashtable))

  (define (accumulator accumulators message field)
    (let ([key (fx+ (fx* message 256) field)])
      (or (hashtable-ref accumulators key #f)
          (let ([a (vector #f #f #f 0)])
            (hashtable-set! accumulators key a)
            a))))

  (define (message-collect! m)
    (for-each
      (lambda (pair)
        (let* ([s (car pair)]
               [raw (slot-raw m s)]
               [x (if (vector? raw)
                      (let loop ([i (fx- (vector-length raw) 1)])
                        (and (fx>= i 0) (or (vector-ref raw i) (loop (fx- i 1)))))
                      raw)])
          ;; A float field could hold what has no whole number of units.
          (when (and (real? x) (< -1e18 x 1e18))
            (vector-set! (cdr pair) 0 x)
            (vector-set! (cdr pair) 1 (slot-info s)))))
      (definition-collects (message-definition m))))

  (define (accumulate! accumulators m c x)
    (let ([a (accumulator accumulators (definition-number (message-definition m))
               (component-number c))]
          [mask (- (expt 2 (component-bits c)) 1)])
      (let ([seed (vector-ref a 0)]
            [info (vector-ref a 1)])
        (when seed
          (let ([units (exact (round (* (+ (scaled seed (info-scale info) (info-offset info))
                                           (component-offset c))
                                        (component-scale c))))])
            (vector-set! a 0 #f)
            (vector-set! a 2 units)
            (vector-set! a 3 (logand units mask)))))
      (let ([units (vector-ref a 2)])
        (vector-set! a 2 (if units (+ units (logand (- x (vector-ref a 3)) mask)) x))
        (vector-set! a 3 x)
        (vector-ref a 2))))

  ;; The bits of a field that its components divide, the first element
  ;; lowest, how many there are, and whether they are one element's. A float
  ;; or a string has no bits to divide.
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
         (values 0 0 #f)]
        [else
         (let loop ([i (fx- size width)] [n 0])
           (if (fx< i 0)
               (values n (fx* size 8) (fx= size width))
               (loop (fx- i width)
                 (logor (ash n (fx* width 8))
                   (bytevector-uint-ref bytes (fx+ pos i)
                     (if big? (endianness big) (endianness little))
                     width)))))])))

  ;; The fields the record's components write, as (number info . value). A
  ;; field the file itself gives a value is not written over.
  (define (expand-components m accumulators)
    (define definition (message-definition m))
    (define out '())
    (define (add! number info value)
      (set! out (cons (cons* number info value) out)))
    (define (components! components n width one-element?)
      ;; A lone component carries the whole value, which a writer may have
      ;; declared wider than the component.
      (define whole?
        (and one-element? (pair? components) (null? (cdr components))
             (not (component-accumulate? (car components)))))
      (let loop ([components components] [position 0])
        (when (and (pair? components) (fx< position width))
          (let* ([c (car components)]
                 [end (if whole? width (fx+ position (component-bits c)))]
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
             (let ([entry (assv number out)]
                   [value (if (eqv? (info-scale info) 1) value (inexact value))])
               (if entry
                   (set-cdr! (cdr entry) (cons value (cddr entry)))
                   (add! number info (list value))))]
            [(not (assv number out))
             (let ([raw (exact (round (* (+ value (info-offset info)) (info-scale info))))]
                   [reading (select m info)])
               (add! number reading
                 (cond
                   [(not (eq? reading info)) (convert-element reading raw)]
                   [(or (type-names (info-type info))
                        (memq (info-type info) '(date-time local-date-time)))
                    (convert-element info raw)]
                   [(eqv? (info-scale info) 1) value]
                   [else (inexact value)]))
               (let ([nested (info-components reading)])
                 (when (pair? nested)
                   (components! nested raw (fold-left fx+ 0 (map component-bits nested)) #t))))]))))
    (for-each
      (lambda (s)
        (let ([components (info-components (select m (slot-info s)))])
          (when (pair? components)
            (let-values ([(n width one-element?) (slot-bits m s)])
              (components! components n width one-element?)))))
      (definition-expandable definition))
    (for-each
      (lambda (entry)
        (when (info-array? (cadr entry))
          (set-cdr! (cdr entry) (list->vector (reverse (cddr entry))))))
      out)
    (reverse! out))

  ;; Accumulated components depend on the records before, so they are worked
  ;; out as the record is read; the others when first asked for.
  (define (message-expand! m accumulators)
    (message-expansions-set! m (expand-components m accumulators)))

  (define (expansions m)
    (or (message-expansions m)
        (let ([x (expand-components m #f)])
          (message-expansions-set! m x)
          x)))

  ;;; Developer fields

  (define-record-type description
    (nongenerative)
    (sealed #t)
    (fields name units base-type scale offset native-message native-field))

  ;; The description a field_description record gives, or #f when it does not
  ;; say which field it describes. Returns the field's key as well.
  (define (message-description m)
    (define (number field limit)
      (let ([x (raw-ref m field)])
        (and (fixnum? x) (fx<= 0 x limit) x)))
    (define (text field)
      (let ([x (raw-ref m field)])
        (cond
          [(string? x) x]
          [(vector? x) (vector-ref x 0)]
          [else #f])))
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

  ;;; The public readers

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

  ;; The field number a key names in this record, and the subfield it asks
  ;; for.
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

  ;; The reading and value of a field, or two #f's.
  (define (lookup who m key)
    (check-message who m)
    (let-values ([(number subfield) (resolve who m key)])
      (define (wanted? reading)
        (or (not subfield) (and reading (eq? (info-name reading) subfield))))
      (let* ([raw (and number (raw-ref m number))]
             [info (and number (message-info m number))]
             [reading (and raw info (select m info))])
        (cond
          [raw
           (cond
             [(not (wanted? reading)) (values #f #f)]
             [reading (let ([value (convert reading raw)])
                        (values (and value reading) value))]
             ;; Field 253 is the timestamp in every message.
             [(eqv? number 253) (values #f (if (fixnum? raw) (date raw) raw))]
             [else (values #f raw)])]
          [(and number (memv number (definition-produces (message-definition m)))
                (assv number (expansions m)))
           => (lambda (entry)
                (if (wanted? (cadr entry))
                    (values (cadr entry) (cddr entry))
                    (values #f #f)))]
          [else (values #f #f)]))))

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
                (map (lambda (entry) (cons (info-name (cadr entry)) (cddr entry)))
                  (expansions m)))])
      (let loop ([i (fx- (vector-length slots) 1)] [out expanded])
        (if (fx< i 0)
            (if timestamp
                (cons (cons 'timestamp (date timestamp)) out)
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
                   (cons (cons 'timestamp (if (fixnum? raw) (date raw) raw)) out)]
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
