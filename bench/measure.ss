(import (chezscheme))

(define arguments (command-line-arguments))
(define level (string->number (car arguments)))
(define files (cdr arguments))

(optimize-level level)
(library-directories
  (list (cons "src" (format "build/bench~a/src" level))))
(compile-imported-libraries #t)
(eval '(import (fit)))

(define inputs
  (map (lambda (f) (call-with-port (open-file-input-port f) get-bytevector-all)) files))
(define bytes (apply + (map bytevector-length inputs)))

(define modes
  (list
    (cons "frame" (eval '(lambda (bv) (fit-fold (lambda (n m) (fx+ n 1)) 0 bv))))
    (cons "activity"
      (eval '(lambda (bv)
               (fit-fold
                 (lambda (n m)
                   (if (eqv? (fit-message-number m) 20)
                       (begin
                         (fit-ref m 'timestamp) (fit-ref m 'position-lat) (fit-ref m 'position-long)
                         (fit-ref m 'enhanced-altitude) (fit-ref m 'heart-rate) (fit-ref m 'cadence)
                         (fit-ref m 'enhanced-speed) (fit-ref m 'distance) (fit-ref m 'power)
                         (fit-ref m 'temperature)
                         (fx+ n 1))
                       (begin (fit-fields m) (fx+ n 1))))
                 0 bv))))
    (cons "everything"
      (eval '(lambda (bv)
               (fit-fold (lambda (n m) (fit-fields m) (fit-developer-fields m) (fx+ n 1)) 0 bv))))))

(define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))

;; The median of five passes over every file.
(define (measure decode)
  (let loop ([k 0] [times '()] [allocated 0])
    (if (fx= k 5)
        (values (list-ref (list-sort < times) 2) allocated)
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (for-each decode inputs)
            (let ([used (sstats-difference (statistics) before)])
              (loop (fx+ k 1) (cons (seconds (sstats-real used)) times) (sstats-bytes used))))))))

(for-each
  (lambda (mode)
    (let-values ([(time allocated) (measure (cdr mode))])
      (printf "o~a ~a: ~,3f s, ~,1f MB/s, ~,1f bytes allocated a byte\n"
        level (car mode) time (/ bytes time 1e6) (/ allocated bytes))))
  modes)
