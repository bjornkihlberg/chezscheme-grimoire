#!chezscheme

(library (static-proofs)
  (export prove!
          disprove!
          proven?
          disproven?)

  (import (chezscheme)
          (prefix (static-analysis) core:))

  (define-syntax proof-context-key (identifier-syntax '#:proof-context-key))

  (meta define (get-proofs/disproofs)
    (cond [(symbol-hashtable-ref-cell (core:get-static-analysis-context-state) proof-context-key) => cdr]
          [else '#(() ())]))

  (meta define (prove! proof . proofs)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      proof-context-key
      (lambda (proofs/disproofs)
        (fold-left
          (lambda (proofs/disproofs proof)
            (cond [(member proof (vector-ref proofs/disproofs 1)) (assertion-violationf 'prove! "~s is disproven" proof)]
                  [(member proof (vector-ref proofs/disproofs 0)) proofs/disproofs]
                  [else (vector-set/copy proofs/disproofs 0 (cons proof (vector-ref proofs/disproofs 0)))]))
          proofs/disproofs (cons proof proofs)))
      '#(() ())))

  (meta define (disprove! disproof . disproofs)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      proof-context-key
      (lambda (proofs/disproofs)
        (fold-left
          (lambda (proofs/disproofs disproof)
            (cond [(member disproof (vector-ref proofs/disproofs 0)) (assertion-violationf 'disprove! "~s is proven" disproof)]
                  [(member disproof (vector-ref proofs/disproofs 1)) proofs/disproofs]
                  [else (vector-set/copy proofs/disproofs 1 (cons disproof (vector-ref proofs/disproofs 1)))]))
          proofs/disproofs (cons disproof disproofs)))
      '#(() ())))

  (meta define (proven? proof . proofs)
    (define ps (vector-ref (get-proofs/disproofs) 0))
    (for-all
      (lambda (proof) (not (not (member proof ps))))
      (cons proof proofs)))

  (meta define (disproven? disproof . disproofs)
    (define ds (vector-ref (get-proofs/disproofs) 1))
    (for-all
      (lambda (disproof) (not (not (member disproof ds))))
      (cons disproof disproofs))))
