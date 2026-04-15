#!chezscheme

(import (chezscheme)
        (hash-set)
        (logic types)
        (propagator)
        (amb)
        (dbg))

(guard (e [else (void)])
  (make-type "t")
  (assert-unreachable))

(assert (type? (make-type 'x)))

(assert (symbol=? (type-identifier (make-type 'x)) 'x))

(assert (equal? (make-type 'x) (make-type 'x)))

(assert (not (equal? (make-type 'x) (make-type 'y))))

(assert (equal? (equal-hash (make-type 'x)) (equal-hash (make-type 'x))))

(assert (not (equal? (equal-hash (make-type 'x)) (equal-hash (make-type 'y)))))

(assert (string=? (format #f "~s" (make-type 'x)) "#[type x]"))

(define (var id) (make-cell id unification-inbox))

(guard (e [(amb-condition? e)]
          [else (raise e)])
  (delimit-amb
    (let ([x (var 'x)])
      (type-o x)))
  (assert #f))

(type-o (make-type-variable 'x))

(type-o (make-type '#:x))

(nominal-type-o (make-type '#:x))

(for-all-type-o (make-type '#:x))

(guard (e [(amb-condition? e)]
          [else (raise e)])
  (delimit-amb
    (let ([x (make-type '#:x)])
      (nominal-type-o x)
      (for-all-type-o x)))
  (assert #f))
