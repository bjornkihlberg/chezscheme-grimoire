#!chezscheme

(library (logic types)
  (export make-type-variable
          type-variable?
          type-variable-identifier)

  (import (chezscheme)
          (stream)
          (hash-set)
          (propagator)
          (only (utilities) ~~>)
          (dbg))

  (define-record-type type-variable
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (assert (symbol? identifier))
                  (new identifier)))])

  (export type>=-o)

  (define (type>=-o t0 t1)
    todo))
