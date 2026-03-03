#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (prefix (unification) unification:)
          (dbg))

  (export type?)

  (define-record-type type)

  (export (rename [make-base-type base-type])
          base-type?
          base-type-value)

  (define-record-type base-type
    [parent type]
    [fields value])

  (export (rename [make-super-type super-type])
          super-type?
          super-type-parameter
          super-type-gte
          super-type-lte)

  (define-record-type super-type
    [parent type]
    [fields parameter gte lte]
    [protocol (lambda (new)
                (lambda (gte . kwargs)
                  (let ([lte (cond [(assq 'lte kwargs) => cadr] [else #f])]
                        [parameter (cond [(assq 'parameter kwargs) => cadr] [else #f])])
                    (contract (procedure? gte) gte)
                    (contract (= (procedure-arity-mask gte) #b1000)
                              (procedure-arity-mask gte))
                    (when lte (contract (procedure? lte) lte)
                              (contract (= (procedure-arity-mask lte) #b1000)
                                        (procedure-arity-mask lte)))
                    ((new) parameter gte lte))))])

  (export procedure-type?
          procedure-type-required-effects
          procedure-type-activated-effects
          procedure-type-deactivated-effects
          procedure-type-argument-types
          procedure-type-rest-argument-type
          procedure-type-return-type)

  (define-record-type procedure-type
    [parent type]
    [fields required-effects
            activated-effects
            deactivated-effects
            argument-types
            rest-argument-type
            return-type])

  (export case-procedure-type?
          case-procedure-type-cases)

  (define-record-type case-procedure-type
    [parent type]
    [fields cases])

  (export (rename [make-nominal-type nominal-type])
          nominal-type?
          nominal-type-identifier)

  (define-record-type nominal-type
    [parent type]
    [fields identifier])

  (export (rename [make-forall-type forall-type])
          forall-type?
          forall-type-body/nominals-constructor
          forall-type-body/variables-constructor)

  (define-record-type forall-type
    [parent type]
    [fields body/nominals-constructor
            body/variables-constructor]
    [protocol (lambda (new)
                (lambda (body/nominals-constructor body/variables-constructor)
                  (contract (procedure? body/nominals-constructor)
                            body/nominals-constructor)
                  (contract (= (procedure-arity-mask body/nominals-constructor) #b1)
                            (procedure-arity-mask body/nominals-constructor))
                  (contract (procedure? body/variables-constructor)
                            body/variables-constructor)
                  (contract (= (procedure-arity-mask body/variables-constructor) #b1)
                            (procedure-arity-mask body/variables-constructor))
                  ((new) body/nominals-constructor body/variables-constructor)))])

  (export type>=)

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (unification:make-state))]
      [(t0 t1 state)
        (let type>= ([t0 t0] [t1 t1] [state state])
          (contract (or (type? t0) (unification:var? t0)) t0)
          (contract (or (type? t1) (unification:var? t1)) t1)
          (contract (unification:state? state) state)
          (cond [(unification:var? t0)
                  (let ([t0 (unification:walk t0 state)])
                    (if (unification:var? t0)
                        (unification:unify t0 t1 state)
                        (type>= t0 t1 state)))]
                [(unification:var? t1)
                  (let ([t1 (unification:walk t1 state)])
                    (if (unification:var? t1)
                        (unification:unify t0 t1 state)
                        (type>= t0 t1 state)))]
                [(forall-type? t0) (type>= ((forall-type-body/nominals-constructor t0)) t1 state)]
                [(forall-type? t1) (type>= t0 ((forall-type-body/variables-constructor t1)) state)]
                [(case-procedure-type? t0) todo]
                [(procedure-type? t0) todo]
                [(super-type? t0)
                  (cond [(and (super-type? t1) (super-type-lte t1)) =>
                          (lambda (lte?) (lte? t1 t0 state))]
                        [else ((super-type-gte t0) t0 t1 state)])]
                [else (and (equal? t0 t1) state)]))]))

  (record-type-equal-procedure (record-type-descriptor base-type)
    (lambda (a b e?)
      (e? (base-type-value a)
          (base-type-value b))))

  (record-type-equal-procedure (record-type-descriptor nominal-type)
    (lambda (a b e?)
      (e? (nominal-type-identifier a)
          (nominal-type-identifier b)))))
