#!chezscheme

; TODO disequality
; TODO base types
; TODO union type

(library (unification)
  (export unify
          disunify)

  (import (chezscheme)
          (unification core)
          (dbg))

  (define (failure #:state) #f)

  (define (disunify a b state)
    (meta-cond [(zero? (optimize-level))
                  (when state
                    (unless (state? state)
                      (assertion-violationf
                        'disunify
                        "expected (state? state) or #f but got ~s"
                        state)))])
    (imply
      (lambda (state) (unify a b state))
      failure
      state)))
