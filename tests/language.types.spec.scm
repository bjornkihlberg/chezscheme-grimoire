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
