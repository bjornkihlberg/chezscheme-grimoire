#!chezscheme

(import (chezscheme)
        (unification types)
        (prefix (unification core) core:)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(random-seed 1234567)

(define-record-type my-type
  [parent core:type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define test-type (make-my-type))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'default-type-predicate))
            (assert (equal? (condition-message e) "unknown type ~s"))
            (assert (equal? (condition-irritants e) (list test-type)))]
          [else (raise e)])
  (default-type-predicate test-type 55)
  (assert #f))

(define gen:symbol-not-gensym
  (apply gen:elem-of
    '(a0 b0 c0 d0 e0 f0 g0 h0 i0 j0 k0 l0 m0 n0 o0
      a1 b1 c1 d1 e1 f1 g1 h1 i1 j1 k1 l1 m1 n1 o1)))

(define gen:symbol-gensym (apply gen:elem-of (map (~~> (gensym "sym")) (iota 20))))

(define gen:symbol (gen:one-of gen:symbol-not-gensym gen:symbol-gensym))

(define gen:boolean (gen:elem-of #t #f))

(define gen:type>
  (gen:one-of
    (lambda () (values symbol-type (force gen:symbol)))
    (lambda () (values gensym-symbol-type (force gen:symbol-gensym)))
    (lambda () (values nongensym-symbol-type (force gen:symbol-not-gensym)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t x) (gen:type>)])
    (assert (default-type-predicate t x))))

(define gen:type/>
  (gen:one-of
    (lambda () (values symbol-type (force (gen:fixnum -1000 1000))))
    (lambda () (values symbol-type (force (gen:flonum -1000.0 1000.0))))
    (lambda () (values symbol-type (force (gen:string 3))))
    (lambda () (values symbol-type (force gen:char)))
    (lambda () (values symbol-type (force gen:boolean)))
    (lambda () (values gensym-symbol-type (force gen:symbol-not-gensym)))
    (lambda () (values nongensym-symbol-type (force gen:symbol-gensym)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t x) (gen:type/>)])
    (assert (not (default-type-predicate t x)))))

(define gen:type
  (gen:elem-of
    symbol-type
    gensym-symbol-type
    nongensym-symbol-type))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([t0 (force gen:type)])
    (assert (equal? (default-type-unifier t0 t0) t0))))

(define gen:type>=
  (gen:one-of
    (lambda () (values symbol-type symbol-type))
    (lambda () (values symbol-type gensym-symbol-type))
    (lambda () (values symbol-type nongensym-symbol-type))
    (lambda () (values gensym-symbol-type gensym-symbol-type))
    (lambda () (values nongensym-symbol-type nongensym-symbol-type))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t0 t1) (gen:type>=)])
    (assert (equal? (default-type-unifier t0 t1) t1))
    (assert (equal? (default-type-unifier t1 t0) t1))))
