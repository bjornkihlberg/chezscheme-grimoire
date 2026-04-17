#!chezscheme

(import (chezscheme)
        (language types core)
        (hash-map)
        (hash-set)
        (only (utilities) ~> check-assertion-violationf)
        (dbg))

(print-gensym 'pretty)

(define-syntax expect-error
  (syntax-rules ()
    [(_ body)
      (let ([who '#:success])
        (guard (e [(and (who-condition? e) (eq? (condition-who e) who))
                    (syntax-error #'body "expected error but got result")]
                  [else (void)])
          body
          (raise (make-who-condition who))))]))

(expect-error (make-quantified-type 'yo (lambda (x) x)))

(assert (=  (equal-hash (make-quantified-type 'for-all (lambda (x) x)))
            (equal-hash (make-quantified-type 'for-all (lambda (y) y)))
            (equal-hash (make-quantified-type 'for-all (lambda (x y) x)))
            (equal-hash (make-quantified-type 'for-all (lambda (x y) y)))))

(assert (=  (equal-hash (make-quantified-type 'for-all (lambda (x) x)))
            (equal-hash (make-quantified-type 'for-all (lambda (x) (make-quantified-type 'for-all (lambda (y) x)))))
            (equal-hash (make-quantified-type 'for-all (lambda (x) (make-quantified-type 'for-all (lambda (y) y)))))))

(assert (=  (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't '() (list x y)))))
            (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't '() (list y x)))))))

(assert (not (= (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't '() (list x y)))))
                (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't '() (list x x))))))))

(assert (not (= (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't (list x) '()))))
                (equal-hash (make-quantified-type 'for-all (lambda (x y) (make-nominal-type 't '() (list x))))))))
