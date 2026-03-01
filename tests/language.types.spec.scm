#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (dbg))

(print-gensym 'pretty)

(assert (eq? (core:compile-type-expression '()) the-type-void))
(assert (core:type>= the-type-void the-type-void))

(let ([type (core:compile-type-expression 5)])
  (assert (core:base-type? type))
  (assert (equal? (core:base-type-value type) 5))
  (assert (core:type>= type (core:compile-type-expression 5)))
  (assert (not (core:type>= type (core:compile-type-expression 4)))))

(assert (core:type>= the-type-number the-type-number))
(assert (not (core:type>= (core:compile-type-expression 4) the-type-number)))
(assert (core:type>= the-type-number (core:compile-type-expression 4)))

(assert (core:type>= the-type-number (core:compile-type-expression 4.0)))
(assert (core:type>= the-type-number the-type-exact-number))
(assert (not (core:type>= the-type-exact-number the-type-number)))
(assert (not (core:type>= the-type-exact-number (core:compile-type-expression 4.0))))
(assert (core:type>= the-type-exact-number the-type-exact-number))
(assert (core:type>= the-type-exact-number (core:compile-type-expression 4)))

(let ([type (core:compile-type-expression 'exact-number `([exact-number . ,the-type-exact-number]))])
  (assert (core:type>= type the-type-exact-number))
  (assert (core:type>= the-type-exact-number type)))
