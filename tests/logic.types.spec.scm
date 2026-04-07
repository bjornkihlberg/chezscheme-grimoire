#!chezscheme

(import (chezscheme)
        (logic types)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'make-type-variable))
            (assert (equal? (condition-message e) "expected (symbol? identifier) but got ~s"))
            (assert (equal? (condition-irritants e) '("t")))]
          [else (raise e)])
  (make-type-variable "t")
  (assert #f))

(let ([x (make-type-variable)])
  (assert (cell? x))
  (assert (type-variable? x))
  (assert (not (unbound? (cell-state x))))
  (assert (unbound-type? (cell-state x))))

(assert (=  (equal-hash (make-nominal-type 'x))
            (equal-hash (make-nominal-type 'x))))

(assert (not (= (equal-hash (make-nominal-type 'x))
                (equal-hash (make-nominal-type 'y)))))

(assert (=  (equal-hash (make-nominal-type 'x (vector (make-nominal-type 'a)) (vector (make-nominal-type 'b)) (make-nominal-type 'c) (make-nominal-type 'd)))
            (equal-hash (make-nominal-type 'x (vector (make-nominal-type 'a)) (vector (make-nominal-type 'b)) (make-nominal-type 'c) (make-nominal-type 'd)))))

(assert (not (= (equal-hash (make-nominal-type 'x (vector (make-nominal-type 'a)) (vector (make-nominal-type 'b)) (make-nominal-type 'c) (make-nominal-type 'd)))
                (equal-hash (make-nominal-type 'x (vector (make-nominal-type 'a)) (vector (make-nominal-type 'b)) (make-nominal-type 'd) (make-nominal-type 'd))))))

(assert (equal? (make-nominal-type 'x) (make-nominal-type 'x)))

(assert (not (equal? (make-nominal-type 'x) (make-nominal-type 'y))))

(let ([t (make-type-variable 't)]
      [u (make-type-variable 'u)])
  (assert (equal? (type-upper-ungroundedness (make-nominal-type 'x (vector t t) (vector (make-nominal-type 'b)) (make-nominal-type 'c) (make-nominal-type 'd)))
                  (list t)))
  (assert (equal? (type-lower-ungroundedness (make-nominal-type 'x (vector t t) (vector (make-nominal-type 'b)) (make-nominal-type 'c) (make-nominal-type 'd)))
                  '()))
  (assert (equal? (type-upper-ungroundedness (make-nominal-type 'x (vector t u t) (vector (make-nominal-type 'b)) u t))
                  (list t u)))
  (assert (equal? (type-lower-ungroundedness (make-nominal-type 'x (vector t u t) (vector (make-nominal-type 'b)) u t))
                  (list t))))
