#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (prefix (unification) unification:)
        (dbg))

(print-gensym 'pretty)

(assert (eq? (((compile-type-expression #'()) '()) #f) the-type-void))
(assert (core:type>= the-type-void the-type-void))

(let ([type (((compile-type-expression #'5) '()) #f)])
  (assert (core:base-type? type))
  (assert (equal? (core:base-type-value type) 5))
  (assert (core:type>= type (((compile-type-expression #'5) '()) #f)))
  (assert (not (core:type>= type (((compile-type-expression #'4) '()) #f)))))

(assert (core:type>= the-type-number the-type-number))
(assert (not (core:type>= (((compile-type-expression #'4) '()) #f) the-type-number)))
(assert (core:type>= the-type-number (((compile-type-expression #'4) '()) #f)))

(assert (core:type>= the-type-number (((compile-type-expression #'4.0) '()) #f)))
(assert (core:type>= the-type-number the-type-exact-number))
(assert (not (core:type>= the-type-exact-number the-type-number)))
(assert (not (core:type>= the-type-exact-number (((compile-type-expression #'4.0) '()) #f))))
(assert (core:type>= the-type-exact-number the-type-exact-number))
(assert (core:type>= the-type-exact-number (((compile-type-expression #'4) '()) #f)))

(let ([type (((compile-type-expression #'exact-number `([,#'exact-number . ,the-type-exact-number])) '()) #f)])
  (assert (core:type>= type the-type-exact-number))
  (assert (core:type>= the-type-exact-number type)))

(let ([type (((compile-type-expression #'(=> (a) a) base-environment) '()) #f)])
  (assert (core:forall-type? type))
  (assert (core:nominal-type? ((core:forall-type-body/nominals-constructor type))))
  (assert (not (core:type>= ((core:forall-type-body/nominals-constructor type))
                            ((core:forall-type-body/nominals-constructor type)))))
  (assert (unification:var? ((core:forall-type-body/variables-constructor type))))
  (assert (core:type>=
            ((core:forall-type-body/variables-constructor type))
            ((core:forall-type-body/variables-constructor type))))
  (assert (core:type>=
            ((core:forall-type-body/variables-constructor type))
            ((core:forall-type-body/nominals-constructor type))))
  (assert (core:type>=
            ((core:forall-type-body/nominals-constructor type))
            ((core:forall-type-body/variables-constructor type)))))

(guard (e [(syntax-violation? e)
            (contract (equal? (condition-message e) "unexpected procedure application")
                      (condition-message e))]
          [else raise e])
  (((compile-type-expression #'((pair number number) number number) base-environment) '()) #f)
  (assert #f))

(guard (e [(syntax-violation? e)
            (contract (equal? (condition-message e) "expected (pair type type) but got")
                      (condition-message e))]
          [else raise e])
  (((compile-type-expression #'(pair number) base-environment) '()) #f)
  (assert #f))

(let ([t0 (((compile-type-expression #'(pair number number) base-environment) '()) #f)]
      [t1 (((compile-type-expression #'(pair integer integer) base-environment) '()) #f)])
  (assert (core:super-type? t0))
  (assert (core:super-type? t1))
  (assert (core:type>= t0 t0))
  (assert (core:type>= t1 t1))
  (assert (core:type>= t0 t1))
  (assert (not (core:type>= t1 t0))))
