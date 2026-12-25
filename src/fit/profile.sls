#!chezscheme
(library (fit profile)
  (export
    message-type-of message-type-name message-type-field message-type-name-ref message-type-targets

    info-number info-name info-type info-array? info-scale info-offset info-units
    info-components info-subfields info-references

    component-number component-bits component-scale component-offset component-accumulate?

    type-names)
  (import (chezscheme) (fit tables))

  (define-record-type component
    (nongenerative)
    (sealed #t)
    (fields number bits scale offset accumulate?))

  ;; A field's reading, or one of the readings a subfield gives it.
  (define-record-type info
    (nongenerative)
    (sealed #t)
    (fields number name type array? scale offset units components
            subfields          ; readings to choose from, in order
            references))       ; ((field-number . value) ...) that choose this one

  (define-record-type message-type
    (nongenerative)
    (sealed #t)
    (fields name
            by-number          ; number -> info
            by-name            ; name -> (number . subfield-name-or-#f)
            targets))          ; numbers of the fields that components accumulate into

  (define (table->component c)
    (apply make-component (vector->list c)))

  (define (table->info entry)
    (let-values ([(number name type array? scale offset units components subfields)
                  (apply values (vector->list entry))])
      (make-info number name type array? scale offset units (map table->component components)
        (map (lambda (s)
               (let-values ([(sub-name sub-type sub-scale sub-offset sub-units sub-components references)
                             (apply values (vector->list s))])
                 (make-info number sub-name sub-type array? sub-scale sub-offset sub-units
                   (map table->component sub-components) '() references)))
             subfields)
        '())))

  (define (table->message-type entry)
    (let ([infos (map table->info (cddr entry))]
          [by-number (make-eqv-hashtable)]
          [by-name (make-eq-hashtable)])
      (for-each
        (lambda (i)
          (hashtable-set! by-number (info-number i) i)
          (hashtable-set! by-name (info-name i) (cons (info-number i) #f))
          (for-each
            (lambda (s) (hashtable-set! by-name (info-name s) (cons (info-number i) (info-name s))))
            (info-subfields i)))
        infos)
      (make-message-type (cadr entry) by-number by-name
        (let ([targets '()])
          (for-each
            (lambda (i)
              (for-each
                (lambda (reading)
                  (for-each
                    (lambda (c)
                      (when (and (component-accumulate? c)
                                 (not (memv (component-number c) targets)))
                        (set! targets (cons (component-number c) targets))))
                    (info-components reading)))
                (cons i (info-subfields i))))
            infos)
          targets))))

  (define message-types
    (let ([table (make-eqv-hashtable)])
      (for-each
        (lambda (entry) (hashtable-set! table (car entry) (table->message-type entry)))
        message-table)
      table))

  (define types
    (let ([table (make-eq-hashtable)])
      (for-each
        (lambda (entry)
          (let ([names (make-eqv-hashtable)])
            (for-each (lambda (pair) (hashtable-set! names (car pair) (cdr pair))) (cdr entry))
            (hashtable-set! table (car entry) names)))
        type-table)
      table))

  (define (message-type-of number)
    (hashtable-ref message-types number #f))

  (define (message-type-field type number)
    (hashtable-ref (message-type-by-number type) number #f))

  (define (message-type-name-ref type name)
    (hashtable-ref (message-type-by-name type) name #f))

  ;; The value -> symbol table of a type whose values are names, or #f.
  (define (type-names type)
    (hashtable-ref types type #f)))
