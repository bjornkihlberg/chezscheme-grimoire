#!chezscheme

(import (chezscheme)
        (hash-set)
        (logic types)
        (propagator)
        (amb)
        (dbg))

(guard (e [else (void)])
  (make-type-variable "t")
  (assert-unreachable))

(assert (type-variable? (make-type-variable 'x)))

(assert (symbol=? (type-variable-identifier (make-type-variable 'x)) 'x))
