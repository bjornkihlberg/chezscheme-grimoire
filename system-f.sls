#!chezscheme

(library (system-f)
  (export type>=
          make-new-type
          new-type?
          new-type-identifier

          make-type-unification-state)

  (import (chezscheme)
          (dbg))

  (define-record-type new-type
    [fields identifier
            parameters
            is-supertype-of
            is-subtype-of]
    [protocol (lambda (new)
                (lambda (identifier is-supertype-of . kwargs)
                  (let ([ps (cond [(assq 'parameters kwargs) => cdr] [else #f])]
                        [p? (cond [(assq 'is-subtype-of kwargs) => cdr] [else #f])])
                    (meta-cond [(zero? (optimize-level))
                                  (when p?
                                    (unless (procedure? p?) (assertion-violationf 'make-new-type "expected (procedure? is-subtype-of) but got ~s" p?))
                                    (unless (= (procedure-arity-mask p?) #b10) (assertion-violationf 'make-new-type "expected (= (procedure-arity-mask is-subtype-of) #b10) but got ~s" (procedure-arity-mask p?))))
                                  (unless (symbol? identifier) (assertion-violationf 'make-new-type "expected (symbol? identifier) but got ~s" identifier))
                                  (unless (procedure? is-supertype-of) (assertion-violationf 'make-new-type "expected (procedure? is-supertype-of) but got ~s" is-supertype-of))
                                  (unless (= (procedure-arity-mask is-supertype-of) #b10) (assertion-violationf 'make-new-type "expected (= (procedure-arity-mask is-supertype-of) #b10) but got ~s" (procedure-arity-mask is-supertype-of)))])
                    (new identifier ps is-supertype-of p?))))])

  (define-record-type nom-type
    [fields name identifier])

  (define-record-type var-type
    [fields name identifier])

  (define-record-type forall-type
    [fields variables expression])

  (define-record-type function-type
    [fields arguments returns])

  (define-record-type type-unification-state
    [fields substitutions]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [() (make (make-eq-hashtable))]
                    [(substitutions)
                      (meta-cond [(zero? (optimize-level))
                                    (unless (eq-hashtable? substitutions) (assertion-violationf 'make-type-unification-state "expected (eq-hashtable? substitutions) but got ~s" substitutions))])
                      (new substitutions)])))])

  (define var-type-environment
    (meta-cond
      [(zero? (optimize-level))
        (make-parameter (make-type-unification-state)
                        (lambda (new-type-unification-state)
                          (if (type-unification-state? new-type-unification-state)
                              new-type-unification-state
                              (assertion-violationf 'var-type-environment "expected type-unification-state? but got ~s" new-type-unification-state))))]
      [else (make-parameter (make-type-unification-state))]))

  (define type>=
    (case-lambda
      [(t0 t1) (type>= (var-type-environment) t0 t1)]
      [(var-type-environment t0 t1)
        (meta-cond [(zero? (optimize-level))
                      (unless (type-unification-state? var-type-environment)
                        (assertion-violationf 'type>= "expected type-unification-state? but got ~s" var-type-environment))])
        (cond [(equal? t0 t1) var-type-environment]
              [(and (new-type? t1) (new-type-is-subtype-of t1)) => (lambda (p?) (assert #f))]
              [(new-type? t0)    (and ((new-type-is-supertype-of t0) t1) var-type-environment)]
              [(var-type? t0)    (assert #f)]
              [(var-type? t1)    (assert #f)]
              [(forall-type? t0) (assert #f)]
              [(forall-type? t1) (assert #f)]
              [(and (function-type? t0) (function-type? t1)) (assert #f)]
              [else #f])]))

  (record-type-equal-procedure (record-type-descriptor type-unification-state)
    (lambda (a b e?)
      (let ([a-subst (type-unification-state-substitutions a)]
            [b-subst (type-unification-state-substitutions b)])
        (and
          (= (hashtable-size a-subst) (hashtable-size b-subst))
          (call/1cc
            (lambda (k)
              (let-values ([(ks vs) (hashtable-entries a-subst)])
                (vector-for-each
                  (lambda (k v)
                    (assert #f))
                  ks vs)
                #t))))))))
