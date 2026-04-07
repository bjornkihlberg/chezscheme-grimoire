#!chezscheme

(library (logic types)
  (export unbound-type?
          type-reducer
          make-type-variable)

  (import (chezscheme)
          (propagator)
          (hash-set)
          (amb)
          (dbg))

  (define-syntax unbound-type (identifier-syntax '#:unbound-type))

  (define (unbound-type? x) (eq? x unbound-type))

  (define make-type-variable
    (case-lambda
      [() (make-type-variable (gensym "t"))]
      [(identifier)
        (meta-cond [(zero? (optimize-level))
                      (unless (symbol? identifier)
                        (assertion-violationf
                          'make-type-variable
                          "expected (symbol? identifier) but got ~s"
                          identifier))])
        (make-cell identifier type-reducer unbound-type)]))

  (define (type-reducer #:state #:message)
    todo))
