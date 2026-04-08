#!chezscheme

(import (chezscheme)
        (hash-set)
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
                  (list t)))
  (assert (=  (equal-hash (type-upper-ungroundedness (make-nominal-type 'x (vector t u t) (vector u) u t)))
              (equal-hash (type-upper-ungroundedness (make-nominal-type 'x (vector t u t) (vector u) u t)))))
  (assert (not (= (equal-hash (type-upper-ungroundedness (make-nominal-type 'x (vector t u t) (vector u) t u)))
                  (equal-hash (type-upper-ungroundedness (make-nominal-type 'x (vector t u t) (vector u) u t)))))))

(let ([t (make-quantified-type 'for-all (lambda (x) (make-nominal-type 'x)))])
  (assert (quantified-type? t))
  (assert (logbit? 1 (procedure-arity-mask (quantified-type-constructor t))))
  (assert (equal? ((quantified-type-constructor t) #f)
                  (make-nominal-type 'x))))

(let ([t (make-quantified-type 'for-all (lambda (x) x))])
  (assert (quantified-type? t))
  (assert (equal? (type-upper-ungroundedness t) '()))
  (assert (equal? (type-lower-ungroundedness t) '()))
  (assert (logbit? 1 (procedure-arity-mask (quantified-type-constructor t))))
  (assert (equal? ((quantified-type-constructor t) 55)
                  55)))

(assert (=  (equal-hash (make-quantified-type 'for-all (lambda (x) x)))
            (equal-hash (make-quantified-type 'for-all (lambda (y) y)))))

(assert (=  (equal-hash (make-quantified-type 'for-all (lambda (x y) x)))
            (equal-hash (make-quantified-type 'for-all (lambda (y x) y)))))

(assert (not (= (equal-hash (make-quantified-type 'for-all (lambda (x y) x)))
                (equal-hash (make-quantified-type 'for-all (lambda (x y) y))))))

(let ([t (make-type-variable 't)])
  (let ([u (make-quantified-type 'for-all (lambda (x) t))])
    (assert (equal? (type-upper-ungroundedness u) (list t)))
    (assert (equal? (type-lower-ungroundedness u) '())))
  (let ([u (make-quantified-type 'for-all (lambda (x) (make-nominal-type 'u (vector t) (vector x))))])
    (assert (equal? (type-upper-ungroundedness u) (list t)))
    (assert (equal? (type-lower-ungroundedness u) '())))
  (let ([u (make-quantified-type 'for-all (lambda (x) (make-nominal-type 'u (vector x) (vector t))))])
    (assert (equal? (type-upper-ungroundedness u) '()))
    (assert (equal? (type-lower-ungroundedness u) (list t)))))

(assert (equal? (make-union-of (hash-set))
                (make-union-of (hash-set))))

(assert (equal? (make-union-of (hash-set (make-nominal-type 't)))
                (make-union-of (hash-set (make-nominal-type 't)))))

(assert (equal? (make-union-of (hash-set (make-nominal-type 't) (make-nominal-type 't)))
                (make-union-of (hash-set (make-nominal-type 't)))))

(assert (equal? (make-union-of (hash-set (make-nominal-type 't) (make-nominal-type 'u)))
                (make-union-of (hash-set (make-nominal-type 'u) (make-nominal-type 't)))))

(let ([ut (make-intersection-of (hash-set))])
  (assert (intersection-of? ut)))

(assert (equal? (make-intersection-of (hash-set))
                (make-intersection-of (hash-set))))

(assert (equal? (make-intersection-of (hash-set (make-nominal-type 't)))
                (make-intersection-of (hash-set (make-nominal-type 't)))))

(assert (equal? (make-intersection-of (hash-set (make-nominal-type 't) (make-nominal-type 't)))
                (make-intersection-of (hash-set (make-nominal-type 't)))))

(assert (equal? (make-intersection-of (hash-set (make-nominal-type 't) (make-nominal-type 'u)))
                (make-intersection-of (hash-set (make-nominal-type 'u) (make-nominal-type 't)))))

(let ([ut (make-intersection-of (hash-set))])
  (assert (intersection-of? ut)))
