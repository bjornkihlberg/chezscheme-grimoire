#!chezscheme

; TODO global metadata hashtable for dynamic input

(library (proofs core)
  (export make-dynamic-input
          dynamic-input?
          dynamic-input-identifier
          initial-prover-context
          current-prover-context
          prover-context-state
          make-prover-context)

  (import (chezscheme)
          (only (unification core)
            make-var
            var?
            state?
            initial-state)
          (hash-map)
          (hash-set)
          (dbg))

  (define-condition-type &prover &condition make-prover-condition prover-condition?)

  (module ()
    (export make-dynamic-input
            dynamic-input?
            dynamic-input-identifier)

    (define-record-type dynamic-input
      [fields identifier]
      [protocol (lambda (new)
                  (rec make-dynamic-input
                    (case-lambda
                      [() (make-dynamic-input (gensym "dyn"))]
                      [(identifier)
                        (force method-initialization)
                        (new (make-var identifier))])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor dynamic-input)
                      (lambda (a b e?) (e? (dynamic-input-identifier a) (dynamic-input-identifier b))))

                    (record-type-hash-procedure (record-type-descriptor dynamic-input)
                      (lambda (r hash) (hash (dynamic-input-identifier r))))))))

  (module ()
    (export make-prover-context
            prover-context?
            prover-context-state)

    (define-record-type prover-context
      [fields state]
      [protocol (lambda (new)
                  (rec make-prover-context
                    (case-lambda
                      [() (make-prover-context initial-state)]
                      [(state)
                        (meta-cond [(fx= (debug-level) 3) (assert (state? state))])
                        (force method-initialization)
                        (new state)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor prover-context)
                      (lambda (a b e?) (e? (prover-context-state a) (prover-context-state b))))

                    (record-type-hash-procedure (record-type-descriptor prover-context)
                      (lambda (r hash) (hash (prover-context-state r))))))))

  (define initial-prover-context (make-prover-context))

  (define current-prover-context
    (make-parameter initial-prover-context
      (lambda (current-prover-context)
        (meta-cond [(fx= (debug-level) 3) (prover-context? current-prover-context)])
        current-prover-context))))
