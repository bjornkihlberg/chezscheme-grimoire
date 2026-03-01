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
  (assert (equal? (dbg (core:base-type-value type)) 5))
  (assert (core:type>= type (core:compile-type-expression 5)))
  (assert (not (core:type>= type (core:compile-type-expression 4)))))
