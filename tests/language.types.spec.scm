#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (prefix (unification) unification:)
        (dbg))

(print-gensym 'pretty)

(assert (eq? ((compile-type-expression #'()) '()) the-type-void))
(assert (unification:state? (core:type>= the-type-void the-type-void)))

(let ([type ((compile-type-expression #'5) '())])
  (assert (core:base-type? type))
  (assert (equal? (core:base-type-value type) 5))
  (assert (unification:state? (core:type>= type ((compile-type-expression #'5) '()))))
  (assert (not (core:type>= type ((compile-type-expression #'4) '())))))

(assert (unification:state? (core:type>= the-type-number the-type-number)))
(assert (not (core:type>= ((compile-type-expression #'4) '()) the-type-number)))
(assert (unification:state? (core:type>= the-type-number ((compile-type-expression #'4) '()))))

(assert (unification:state? (core:type>= the-type-number ((compile-type-expression #'4.0) '()))))
(assert (unification:state? (core:type>= the-type-number the-type-exact-number)))
(assert (not (core:type>= the-type-exact-number the-type-number)))
(assert (not (core:type>= the-type-exact-number ((compile-type-expression #'4.0) '()))))
(assert (unification:state? (core:type>= the-type-exact-number the-type-exact-number)))
(assert (unification:state? (core:type>= the-type-exact-number ((compile-type-expression #'4) '()))))

(let ([type ((compile-type-expression #'exact-number `([,#'exact-number . ,the-type-exact-number])) '())])
  (assert (unification:state? (core:type>= type the-type-exact-number)))
  (assert (unification:state? (core:type>= the-type-exact-number type))))

(let ([type ((compile-type-expression #'(=> (a) a) base-environment) '())])
  (assert (core:forall-type? type))
  (assert (core:nominal-type? ((core:forall-type-body/nominals-constructor type))))
  (assert (not (core:type>= ((core:forall-type-body/nominals-constructor type))
                            ((core:forall-type-body/nominals-constructor type)))))
  (assert (unification:var? ((core:forall-type-body/variables-constructor type))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/variables-constructor type)))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/nominals-constructor type)))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/nominals-constructor type))
              ((core:forall-type-body/variables-constructor type)))))
  (assert (unification:state? (core:type>= type type))))

(guard (e [(syntax-violation? e)
            (contract (equal? (condition-message e) "unexpected procedure application")
                      (condition-message e))]
          [else raise e])
  ((compile-type-expression #'((pair number number) number number) base-environment) '())
  (assert #f))

(guard (e [(syntax-violation? e)
            (contract (equal? (condition-message e) "expected (pair type type) but got")
                      (condition-message e))]
          [else raise e])
  ((compile-type-expression #'(pair number) base-environment) '())
  (assert #f))

(let ([t0 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t1 ((compile-type-expression #'(pair integer integer) base-environment) '())])
  (assert (core:super-type? t0))
  (assert (core:super-type? t1))
  (assert (unification:state? (core:type>= t0 t0)))
  (assert (unification:state? (core:type>= t1 t1)))
  (assert (unification:state? (core:type>= t0 t1)))
  (assert (not (core:type>= t1 t0))))

(let ([t0 ((compile-type-expression #'(=> (a) (pair a a)) base-environment) '())]
      [t1 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t2 ((compile-type-expression #'(pair number integer) base-environment) '())]
      [t3 ((compile-type-expression #'(pair integer number) base-environment) '())])
  (assert (not (core:type>= t0 t1)))
  (assert (unification:state? (core:type>= t1 t0)))
  (assert (not (core:type>= t2 t0)))
  (assert (unification:state? (core:type>= t3 t0))))

(let ([t0 ((compile-type-expression #'(lambda (integer integer) integer) base-environment) '())]
      [t1 ((compile-type-expression #'(lambda (integer integer) number) base-environment) '())]
      [t2 ((compile-type-expression #'(lambda (number number) integer) base-environment) '())])
  (assert (unification:state? (core:type>= t0 t0)))
  (assert (unification:state? (core:type>= t1 t0)))
  (assert (not (core:type>= t0 t1)))
  (assert (unification:state? (core:type>= t1 t2)))
  (assert (not (core:type>= t2 t1))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer ..) integer) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer) integer) base-environment) '())
            ((compile-type-expression #'(lambda (integer integer ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (number integer) integer) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer number number integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer number number integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda () number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (number) number) base-environment) '())
            ((compile-type-expression #'(lambda () integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda () number) base-environment) '())
            ((compile-type-expression #'(lambda (number) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (number ..) number) base-environment) '())
            ((compile-type-expression #'(lambda (number) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (integer ..) number) base-environment) '())
            ((compile-type-expression #'(lambda () integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))
