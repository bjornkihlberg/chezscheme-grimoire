#!chezscheme

(library (system-f)
  (export type>=

          make-new-type
          new-type?
          new-type-identifier

          make-nom-type

          type-unification-state?)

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
    [fields name])

  (define-record-type var-type
    [fields name])

  (define-record-type forall-type
    [fields variables expression]
    [protocol (lambda (new)
                (lambda (variables expression)
                  (meta-cond [(zero? (optimize-level))
                                (unless (list? variables) (assertion-violationf 'make-forall-type "expected (list? variables) but got ~s" variables))
                                (unless (procedure? expression) (assertion-violationf 'make-forall-type "expected (procedure? expression) but got ~s" expression))
                                (unless (not (null? variables)) (assertion-violationf 'make-forall-type "expected (not (null? variables)) but got ~s" variables))
                                (unless (logbit? (length variables) (procedure-arity-mask expression)) (assertion-violationf 'make-forall-type "expected (logbit? (length variables) (procedure-arity-mask expression)) but got ~s" (procedure-arity-mask expression)))
                                (for-each
                                  (lambda (variable)
                                    (unless (or (string? variable) (symbol? variable)) (assertion-violationf 'make-forall-type "expected (or (string? variable) (symbol? variable)) but got ~s" variable)))
                                  variables)])
                  (new variables expression)))])

  (define (forall-type-expression/nom-types t)
    (meta-cond [(zero? (optimize-level))
                  (unless (forall-type? t) (assertion-violationf 'forall-type-expression/nom-types "expected (forall-type? t) but got ~s" t))])
    (apply (forall-type-expression t) (map make-nom-type (forall-type-variables t))))

  (define (forall-type-expression/var-types t)
    (meta-cond [(zero? (optimize-level))
                  (unless (forall-type? t) (assertion-violationf 'forall-type-expression/var-types "expected (forall-type? t) but got ~s" t))])
    (apply (forall-type-expression t) (map make-var-type (forall-type-variables t))))

  (define-record-type function-type
    [fields arguments returns])

  (define-record-type type-unification-state
    [fields substitutions]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [() (make '())]
                    [(substitutions)
                      (meta-cond [(zero? (optimize-level))
                                    (unless (list? substitutions) (assertion-violationf 'make-type-unification-state "expected (list? substitutions) but got ~s" substitutions))
                                    (for-each
                                      (lambda (substitution)
                                        (unless (pair? substitution) (assertion-violationf 'make-type-unification-state "expected (pair? substitution) but got ~s" substitution))
                                        (unless (var-type? (car substitution)) (assertion-violationf 'make-type-unification-state "expected (var-type? (car substitution)) but got ~s" substitution)))
                                      substitutions)])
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
        (cond [(forall-type? t0) todo]
              [(forall-type? t1) todo]
              [(equal? t0 t1) var-type-environment]
              [(and (new-type? t1) (new-type-is-subtype-of t1)) => (lambda (p?) (and (p? t0) var-type-environment))]
              [(new-type? t0)    (and ((new-type-is-supertype-of t0) t1) var-type-environment)]
              [(var-type? t0)    todo]
              [(var-type? t1)    todo]
              [(forall-type? t0) todo]
              [(forall-type? t1) todo]
              [(and (function-type? t0) (function-type? t1)) todo]
              [else #f])])))
