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
      (type-o x)
      (send-message! x 4)))
  (assert #f))

(let ([x (var 'x)])
  (type-o x)
  (send-message! x (make-type 't))
  (assert (equal? (cell-state x) (make-type 't))))
