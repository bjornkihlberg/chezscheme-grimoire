#!chezscheme

(import (chezscheme)
        (proofs core)
        (prefix (unification types) types:)
        (prefix (unification core) core:)
        (only (utilities) ~> ~~>)
        (hash-map)
        (hash-set)
        (dbg))

(core:type-unifier types:default-type-unifier)
(core:type-predicate types:default-type-predicate)

(define number-type
  (types:union-of types:positive-float-type
                  types:negative-float-type
                  types:positive-integer-type
                  types:negative-integer-type
                  0 0.0))

(define boolean-type (types:union-of #t #f))

(define-syntax number-o-identifier (identifier-syntax '#:number-o))

(define (number-o x)
  (if (dynamic-input? x)
      (let*  ([state (prover-context-state (current-prover-context))]
              [x-var (dynamic-input-identifier x)]
              [y (make-dynamic-input (list number-o-identifier (core:var-identifier x-var)))]
              [y-var (dynamic-input-identifier y)])
        (~> state
            (core:type-of y-var boolean-type <>)
            (core:imply (~~> (core:unify y-var #t <>))
                        (~~> (core:type-of x-var number-type <>))
                        <>)
            (core:imply (~~> (core:unify y-var #f <>))
                        (~~>
                          (core:imply
                            (~~> (core:type-of x-var number-type <>))
                            (~~> #f)
                            <>))
                        <>)
            (core:imply (~~> (core:type-of x-var number-type <>))
                        (~~> (core:unify y-var #t <>))
                        <>)
            (core:imply (lambda (state)
                          (cond [(core:type-of x-var number-type state) =>
                                  (~~> (and (not (equal? <> state)) <>))]
                                [else state]))
                        (~~> (core:unify y-var #f <>))
                        <>)
            (current-prover-context (make-prover-context (assert <>))))
        (let ([result (core:walk y-var state)])
          (if (core:var? result) y result)))
      (number? x)))

(assert (equal? (number-o 5)
                #t))

(assert (equal? (number-o "hello")
                #f))

(parameterize ([current-prover-context initial-prover-context])
  (let*  ([x (make-dynamic-input)]
          [x-var (dynamic-input-identifier x)]
          [y (number-o x)]
          [y-var (dynamic-input-identifier y)])
    (assert (dynamic-input? y))
    (let ([state (core:unify x-var 5 (prover-context-state (current-prover-context)))])
      (assert (core:state? state))
      (assert (equal? (core:walk y-var state)
                      #t))
      (parameterize ([current-prover-context (make-prover-context state)])
        (assert (equal? (number-o x)
                        #t))))
    (let ([state (core:unify x-var "hello" (prover-context-state (current-prover-context)))])
      (assert (core:state? state))
      (assert (equal? (core:walk y-var state)
                      #f))
      (parameterize ([current-prover-context (make-prover-context state)])
        (assert (equal? (number-o x)
                        #f))))
    (let ([state (core:unify y-var #t (prover-context-state (current-prover-context)))])
      (assert (core:state? state))
      (assert (equal? (core:walk x-var state)
                      x-var))
      (assert (core:state? (core:unify x-var 1337 state)))
      (assert (not (core:unify x-var "huey" state)))
      (parameterize ([current-prover-context (make-prover-context state)])
        (assert (equal? (number-o x)
                        #t))))
    (let ([state (core:unify y-var #f (prover-context-state (current-prover-context)))])
      (assert (core:state? state))
      (assert (equal? (core:walk x-var state)
                      x-var))
      (assert (not (core:unify x-var 1337 state)))
      (assert (core:state? (core:unify x-var "huey" state)))
      (parameterize ([current-prover-context (make-prover-context state)])
        (assert (equal? (number-o x)
                        #f))))))

(assert (not (equal? (make-dynamic-input) (make-dynamic-input))))
(assert (equal? (make-dynamic-input 'x) (make-dynamic-input 'x)))

(assert (not (= (equal-hash (make-dynamic-input)) (equal-hash (make-dynamic-input)))))
(assert (= (equal-hash (make-dynamic-input 'x)) (equal-hash (make-dynamic-input 'x))))
