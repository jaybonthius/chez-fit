#!chezscheme
(import (chezscheme) (fit) (fit profile))

(define differences (make-hashtable equal-hash equal?))
(define files 0)
(define messages 0)
(define field-count 0)
(define by-number-count 0)

(define (differ! file kind number field ours theirs)
  (let ([key (list kind number field)])
    (hashtable-update! differences key
      (lambda (entry) (cons* (fx+ (car entry) 1) (cdr entry)))
      (list 0 file ours theirs))))

(define (decode file)
  (guard (c [(fit-error? c) (condition-message c)])
    (reverse!
      (fit-fold (lambda (acc m) (cons m acc)) '()
        (call-with-port (open-file-input-port file) get-bytevector-all)))))

(define (same-number? a b tolerance)
  (or (and (nan? a) (nan? b))
      (= a b)
      (<= (abs (- a b)) tolerance)))

(define (field-info m name)
  (let* ([type (message-type-of (fit-message-number m))]
         [ref (and type (symbol? name) (message-type-name-ref type name))]
         [info (and ref (message-type-field type (car ref)))])
    (cond
      [(not info) #f]
      [(cdr ref) (find (lambda (s) (eq? (info-name s) (cdr ref))) (info-subfields info))]
      [else info])))

(define (same-value? ours theirs info tolerance)
  (cond
    [(number? ours)
     (and (number? theirs)
          (or (same-number? ours theirs (max tolerance (* 1e-9 (abs ours))))
              ;; A date: the reference leaves it in FIT seconds.
              (and (= (- ours theirs) fit-epoch) (>= theirs #x10000000))))]
    [(symbol? ours)
     (and (integer? theirs) info
          (eq? ours (hashtable-ref (info-names info) theirs #f)))]
    [(vector? ours)
     (and (vector? theirs)
          (fx= (vector-length ours) (vector-length theirs))
          (for-all (lambda (a b) (if a (same-value? a b info tolerance) (not b)))
            (vector->list ours) (vector->list theirs)))]
    ;; fitdecode gives a byte field as a list of numbers.
    [(and (bytevector? ours) (vector? theirs))
     (equal? (bytevector->u8-list ours) (vector->list theirs))]
    [else (equal? ours theirs)]))

;; Stable, so two fields of one number keep their order.
(define (by-number entries)
  (list-sort (lambda (a b) (fx< (car a) (car b))) entries))

(define level (make-parameter 'raw))

(define (compare-raw! file m reference)
  (let ([ours (by-number (fit-raw-fields m))]
        [theirs (by-number
                  (map (lambda (f) (cons (vector-ref f 0) f))
                    (filter (lambda (f) (not (vector-ref f 4))) reference)))])
    (if (equal? (map car ours) (map car theirs))
        (for-each
          (lambda (a b)
            (let* ([x (cdr a)] [f (cdr b)] [y (vector-ref f 2)])
              (unless (or (equal? x y)
                          (and (bytevector? x) (vector? y)
                               (equal? (bytevector->u8-list x) (vector->list y)))
                          (and (number? x) (number? y) (same-number? x y 0))
                          (and (vector? x) (vector? y) (fx= (vector-length x) (vector-length y))
                               (for-all (lambda (i j) (or (equal? i j) (and i j (= i j))))
                                 (vector->list x) (vector->list y))))
                (unless (or (one-element? x y) (known? m (car a) x (vector-ref f 3) y reference))
                  (differ! file 'raw (fit-message-number m) (car a) x y)))))
          ours theirs)
        (differ! file 'raw-fields (fit-message-number m) #f (map car ours) (map car theirs)))))

;; The ways a reference reads a file differently on purpose are counted apart,
;; each under its reason and the level it shows at.
(define reasons (make-hashtable equal-hash equal?))

(define (explain! reason)
  (hashtable-update! reasons (cons (level) reason) (lambda (n) (fx+ n 1)) 0))

(define (unit-of m number)
  (let* ([type (message-type-of (fit-message-number m))]
         [info (and type (message-type-field type number))])
    (and info (/ 1.0 (info-scale info)))))

(define (component-sources m number reference)
  (let ([type (message-type-of (fit-message-number m))])
    (fold-right
      (lambda (f out)
        (let ([info (and type (message-type-field type (vector-ref f 0)))]
              [value (vector-ref f 3)])
          (if (and info (real? value)
                   (exists (lambda (c) (eqv? (component-number c) number))
                     (info-components info)))
              (cons (cons (vector-ref f 0) value) out)
              out)))
      '()
      reference)))

(define (component-value? m number value units reference)
  (let ([unit (unit-of m number)])
    (and unit (real? value)
         (exists (lambda (source) (same-number? value (cdr source) (* units unit)))
           (component-sources m number reference)))))

(define (cut-off? m number ours theirs reference)
  (let ([unit (unit-of m number)])
    (and unit (real? ours) (real? theirs)
         (not (fit-raw-ref m number))
         (same-number? (- ours theirs) unit (* 1e-6 unit))
         (component-value? m number ours 1e-6 reference))))

;; muktihari expands each of a field a record holds twice, the later over the
;; earlier, and fitdecode lists both.
(define (later-of-two? m number ours theirs reference)
  (let ([sources (component-sources m number reference)])
    (and (pair? sources) (real? ours) (real? theirs)
         (not (fit-raw-ref m number))
         (same-number? ours (cdar sources) (* 1e-6 (unit-of m number)))
         (exists (lambda (later)
                   (and (eqv? (car later) (caar sources))
                        (same-number? theirs (cdr later) (* 1.000001 (unit-of m number)))))
           (cdr sources)))))

;; muktihari reads a field smaller than its base type as a number.
(define (short-number? ours theirs)
  (and (bytevector? ours) (fx= (bytevector-length ours) 1)
       (eqv? (bytevector-u8-ref ours 0) theirs)))

;; muktihari shapes a value by the profile, where the raw level shapes it by
;; how many elements the file holds.
(define (one-element? ours theirs)
  (and (vector? theirs) (fx= (vector-length theirs) 1) (equal? ours (vector-ref theirs 0))))

;; muktihari drops the bytes of a string that are not UTF-8, which (fit)
;; replaces.
(define (only-replacements? ours theirs)
  (let ([first (if (vector? ours) (vector-ref ours 0) ours)])
    (and (not theirs) (string? first)
         (for-all (lambda (c) (char=? c #\xfffd)) (string->list first)))))

(define (component-target? m number)
  (let ([type (message-type-of (fit-message-number m))])
    (and type
         (exists
           (lambda (source)
             (let ([info (message-type-field type source)])
               (and info
                    (exists (lambda (reading)
                              (exists (lambda (c) (eqv? (component-number c) number))
                                (info-components reading)))
                      (cons info (info-subfields info))))))
           (map car (fit-raw-fields m))))))

;; muktihari stops expanding a field's components at the first that is zero,
;; so it lacks what follows, and its running totals fall behind by whole turns
;; of a heart rate timestamp's 12 bits at 1/1024 s.
(define (stopped-at-zero? m ours theirs)
  (and (eqv? (fit-message-number m) 132)
       (vector? ours)
       (or (not theirs)
           (and (vector? theirs)
                (fx<= (vector-length theirs) (vector-length ours))
                (for-all (lambda (a b)
                           (let ([turns (/ (- a b) 4.0)])
                             (= turns (round turns))))
                  (list-head (vector->list ours) (vector-length theirs))
                  (vector->list theirs))))))

;; fitdecode does not start a heart rate's running total from the full
;; timestamp before it, so it is off by whole turns, and gives each value
;; as a field of its own.
(define (unseeded-total? m ours theirs)
  (and (eqv? (fit-message-number m) 132)
       (vector? ours) (real? theirs)
       (let ([turns (/ (- (vector-ref ours 0) theirs) 4.0)])
         (= turns (round turns)))))

(define (first-element? ours theirs)
  (and (vector? ours) (fx> (vector-length ours) 1) (equal? (vector-ref ours 0) theirs)))

;; fitdecode shapes a value by how many elements the file holds, and picks the
;; first element of a developer field's strings.
(define (same-element? a b info tolerance)
  (and (vector? a) (not (vector? b)) (fx> (vector-length a) 0)
       (vector-ref a 0)
       (same-value? (vector-ref a 0) b info tolerance)))

;; fitdecode gives an expanded array an entry for each element, and does not
;; start its running total, so an element may be whole turns off.
(define (element-of-array? m number f all)
  (let ([ours (fit-ref m number)]
        [entries (filter (lambda (g) (and (eqv? (vector-ref g 0) number) (vector-ref g 3))) all)])
    (and (eqv? (fit-message-number m) 132)
         (vector? ours)
         (vector-ref f 4)
         (fx= (vector-length ours) (length entries))
         (let* ([k (fx- (length entries) (length (memq f entries)))]
                [turns (/ (- (vector-ref ours k) (vector-ref f 3)) 4.0)])
           (= turns (round turns))))))

;; The names of two subfields of one field: fitdecode orders subfields unlike
;; the profile muktihari follows, so where two match it picks the other.
(define (sibling-subfields? m a b)
  (let ([type (message-type-of (fit-message-number m))])
    (and (symbol? a) (symbol? b)
         (let ([x (message-type-name-ref type a)] [y (message-type-name-ref type b)])
           (and x y (cdr x) (cdr y) (eqv? (car x) (car y)))))))

(define (known? m number ours theirs raw-theirs reference)
  (cond
    [(unseeded-total? m ours theirs)
     (explain! "the reference does not start a running total from the last full value") #t]
    [(stopped-at-zero? m ours theirs)
     (explain! "the reference stops expanding a field at a component that is zero") #t]
    [(first-element? ours raw-theirs)
     (explain! "the reference keeps only the first element of a field the profile gives one value") #t]
    [(and (fit-raw-ref m number) (component-value? m number theirs 1.000001 reference))
     (explain! "the reference writes a component over the file's own value") #t]
    ;; Only as raw values: everywhere else (fit) gives the component's value.
    [(and (eq? (level) 'raw) (not ours) (component-value? m number theirs 1.000001 reference))
     (explain! "the reference writes a component into a field the file leaves invalid") #t]
    [(cut-off? m number ours theirs reference)
     (explain! "the reference cuts off a fraction of what a component gives") #t]
    [(later-of-two? m number ours theirs reference)
     (explain! "the reference takes the later of a field held twice") #t]
    [(and (symbol? ours) (vector? theirs) (fx= (vector-length theirs) 1))
     (explain! "the reference reads a field shorter than its type as bytes") #t]
    [(short-number? ours raw-theirs)
     (explain! "the reference reads a field shorter than its type as a number") #t]
    [(only-replacements? ours raw-theirs)
     (explain! "the reference drops a string's bytes that are not UTF-8") #t]
    [else #f]))

;; Every field the reference gives a value must be in fit-fields with the
;; same name and value, and no other.
;; The names and scales of a message the profile table leaves out are not
;; (fit)'s to give, so only its raw values are compared.
(define (compare-named! file m all)
  (when (message-type-of (fit-message-number m))
    (compare-known! file m all)))

(define (compare-known! file m all)
  (let loop ([reference (filter (lambda (f) (vector-ref f 3)) all)]
             [ours (fit-fields m)])
    (if (null? reference)
        (for-each
          (lambda (entry)
            (let ([number (or (let ([ref (and (symbol? (car entry))
                                             (message-type-name-ref
                                               (message-type-of (fit-message-number m)) (car entry)))])
                                (and ref (car ref)))
                              (car entry))])
              (cond
                [(only-replacements? (cdr entry) #f)
                 (explain! "the reference drops a string's bytes that are not UTF-8")]
                [(or (stopped-at-zero? m (cdr entry) #f)
                     (and (eqv? (cdr entry) 0) (component-target? m number)))
                 (explain! "the reference stops expanding a field at a component that is zero")]
                [else (differ! file 'extra (fit-message-number m) (car entry) (cdr entry) #f)])))
          ours)
        (let* ([f (car reference)]
               [number (vector-ref f 0)]
               [id (vector-ref f 1)]
               [theirs (vector-ref f 3)]
               [key (cond
                      [(string? id) (string->symbol id)]
                      [(eqv? id 253) 'timestamp]
                      [else id])]
               [entry (assv key ours)])
          (set! field-count (fx+ field-count 1))
          (cond
            [(and (not entry)
                  (find (lambda (e) (sibling-subfields? m (car e) key)) ours))
             => (lambda (other)
                  (explain! "the reference picks another of two subfields that both match")
                  (loop (cdr reference) (remq other ours)))]
            [(not entry)
             (cond
               ;; fitdecode lists what a component expands to beside the
               ;; field the file holds; (fit) has the file's alone.
               [(and (fit-raw-ref m number)
                     (exists (lambda (g)
                               (and (not (eq? g f)) (eqv? (vector-ref g 0) number) (vector-ref g 3)
                                    (or (vector-ref f 4) (vector-ref g 4))))
                       all))
                (explain! "the reference lists a component beside the file's own field")]
               [(stopped-at-zero? m theirs #f)]
               [(later-of-two? m number (fit-ref m number) theirs all)
                (explain! "the reference expands both of a field held twice")]
               [(element-of-array? m number f all)
                (explain! "the reference lists each element of an expanded array as a field")]
               [else (differ! file 'missing (fit-message-number m) key #f theirs)])
             (loop (cdr reference) ours)]
            [else
              (let* ([info (field-info m key)]
                     ;; The reference truncates what a component expands to.
                     [tolerance (if (and (vector-ref f 4) info)
                                    (/ 1.0 (info-scale info))
                                    0)])
                (cond
                  [(same-value? (cdr entry) theirs info tolerance)]
                  [(or (same-element? (cdr entry) theirs info tolerance)
                       (same-element? theirs (cdr entry) info tolerance))
                   (explain! "the reference shapes an array by the file, not by the profile")]
                  [(known? m number (cdr entry) theirs (vector-ref f 2) all)]
                  [else (differ! file 'value (fit-message-number m) key (cdr entry) theirs)])
                (loop (cdr reference) (remq entry ours)))])))))

;; fit-ref is what a reader calls, so each number is held to the first value
;; the reference gives it, the file's own before an expanded one.
(define (compare-by-number! file m reference)
  (when (message-type-of (fit-message-number m))
    (for-each
      (lambda (number)
        (let* ([valued (filter (lambda (f) (and (eqv? (vector-ref f 0) number) (vector-ref f 3)))
                         reference)]
               [own (remp (lambda (f) (vector-ref f 4)) valued)]
               [f (cond [(pair? own) (car own)] [(pair? valued) (car valued)] [else #f])]
               [ours (fit-ref m number)])
          (set! by-number-count (fx+ by-number-count 1))
          (cond
            [f
             (let* ([theirs (vector-ref f 3)]
                    [id (vector-ref f 1)]
                    [info (and (string? id) (field-info m (string->symbol id)))]
                    [tolerance (if (and (vector-ref f 4) info) (/ 1.0 (info-scale info)) 0)])
               (cond
                 [(and ours (same-value? ours theirs info tolerance))]
                 [(and ours
                       (or (same-element? ours theirs info tolerance)
                           (same-element? theirs ours info tolerance)))
                  (explain! "the reference shapes an array by the file, not by the profile")]
                 [(known? m number ours theirs (vector-ref f 2) reference)]
                 [else (differ! file 'fit-ref (fit-message-number m) number ours theirs)]))]
            [(not ours)]
            [(only-replacements? ours #f)
             (explain! "the reference drops a string's bytes that are not UTF-8")]
            [(or (stopped-at-zero? m ours #f)
                 (and (eqv? ours 0) (component-target? m number)))
             (explain! "the reference stops expanding a field at a component that is zero")]
            [else (differ! file 'fit-ref (fit-message-number m) number ours #f)])))
      (fold-right
        (lambda (number out) (if (memv number out) out (cons number out)))
        '()
        (append (map car (fit-raw-fields m))
          (map (lambda (f) (vector-ref f 0)) reference))))))

(define (compare-developers! file m reference)
  (let ([ours (fit-developer-fields m)])
    (for-each
      (lambda (f)
        (let ([d (find (lambda (d)
                         (and (eqv? (fit-developer-field-data-index d) (vector-ref f 0))
                              (eqv? (fit-developer-field-number d) (vector-ref f 1))))
                   ours)])
          (set! field-count (fx+ field-count 1))
          (cond
            [(not d)
             (when (vector-ref f 2)
               (differ! file 'developer-missing (fit-message-number m) (vector-ref f 1) #f (vector-ref f 2)))]
            [else
             (let ([x (fit-developer-field-raw-value d)] [y (vector-ref f 2)])
               (unless (or (equal? x y)
                          (and (bytevector? x) (vector? y)
                               (equal? (bytevector->u8-list x) (vector->list y))) (and (number? x) (number? y) (same-number? x y 0)))
                 (if (first-element? x y)
                     (explain! "the reference keeps only the first element of a developer field")
                     (differ! file 'developer (fit-message-number m) (vector-ref f 1) x y))))])))
      reference)
    (unless (fx>= (length reference) (length ours))
      (differ! file 'developer-extra (fit-message-number m) #f (length ours) (length reference)))))

(let loop ([file #f] [queue '()])
  (define (finish!)
    (when (pair? queue)
      (differ! file 'count #f #f (length queue) 0)))
  (let ([datum (read)])
    (cond
      [(eof-object? datum) (finish!)]
      [(eq? (car datum) 'file)
       (finish!)
       (set! files (fx+ files 1))
       (let ([decoded (decode (cadr datum))])
         (cond
           [(string? decoded)
            (differ! (cadr datum) 'we-failed #f #f decoded #f)
            (loop (cadr datum) '())]
           [else (loop (cadr datum) decoded)]))]
      [(eq? (car datum) 'failed)
       (differ! file 'reference-failed #f #f #f (cadr datum))
       (loop file '())]
      [(null? queue)
       (differ! file 'count #f #f 0 1)
       (loop file queue)]
      [else
       (let ([m (car queue)])
         (set! messages (fx+ messages 1))
         (cond
           [(eqv? (fit-message-number m) (car datum))
            (parameterize ([level 'raw]) (compare-raw! file m (cadr datum)))
            (parameterize ([level 'named]) (compare-named! file m (cadr datum)))
            (parameterize ([level 'fit-ref]) (compare-by-number! file m (cadr datum)))
            (parameterize ([level 'developer]) (compare-developers! file m (caddr datum)))
            (loop file (cdr queue))]
           [else
            (differ! file 'order #f #f (fit-message-number m) (car datum))
            (loop file '())]))])))

(printf "~a files, ~a messages, ~a fields compared, ~a more through fit-ref\n"
  files messages field-count by-number-count)
(vector-for-each
  (lambda (key)
    (printf "~a ~a values differ because ~a\n" (hashtable-ref reasons key 0) (car key) (cdr key)))
  (vector-sort
    (lambda (a b) (string<? (format "~a ~a" (cdr a) (car a)) (format "~a ~a" (cdr b) (car b))))
    (hashtable-keys reasons)))
(let-values ([(keys entries) (hashtable-entries differences)])
  (vector-for-each
    (lambda (key entry)
      (apply printf "~a message ~a field ~a: ~a times" (append key (list (car entry))))
      (apply printf ", first in ~a, ours ~s, reference ~s\n" (cdr entry)))
    keys entries)
  (exit (if (fx= (vector-length keys) 0) 0 1)))
