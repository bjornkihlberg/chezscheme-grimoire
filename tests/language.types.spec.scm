#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (dbg))

(print-gensym 'pretty)

(assert (eq? (core:compile-type-expression '()) the-type-void))
(assert (core:type>= the-type-void the-type-void))
