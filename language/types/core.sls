#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (prefix (unification) unification:)
          (prefix (language utilities) utilities:)
          (dbg))

  (define-syntax contract
    (syntax-rules ()
      [(m expr value) (= (optimize-level) 0)
        (unless expr (syntax-violation 'm (format "expected ~s but got ~s in" 'expr value) #'value))]
      [(_ _ _) (begin)]))

  (export type?)

  (define-record-type type)

  (export base-type?
          base-type-value)

  (define-record-type base-type
    [parent type]
    [fields value])

  (export (rename [make-super-type super-type])
          super-type?
          super-type-identifier
          super-type-parameters
          super-type-gte
          super-type-lte)

  (define-record-type super-type
    [parent type]
    [fields identifier parameters gte lte]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(identifier parameters gte) (make identifier parameters gte #f)]
                    [(identifier parameters gte lte)
                      (contract (symbol? identifier) identifier)
                      (contract (procedure? gte) gte)
                      (contract (= (procedure-arity-mask gte) #b100) (procedure-arity-mask gte))
                      (when lte (contract (procedure? lte) lte)
                                (contract (= (procedure-arity-mask lte) #b100) (procedure-arity-mask lte)))
                      ((new) identifier parameters gte lte)])))])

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

  (export nominal-type?
          nominal-type-identifier)

  (define-record-type nominal-type
    [parent type]
    [fields identifier])

  (export forall-type?
          forall-type-body/nominals
          forall-type-body/variables)

  (define-record-type forall-type
    [parent type]
    [fields body/nominals
            body/variables])

  (export type>=)

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (unification:make-state))]
      [(t0 t1 state)
        (let type>= ([t0 t0] [t1 t1] [state state])
          (cond [(unification:var? t0) todo]
                [(unification:var? t1) todo]
                [(forall-type? t0) todo]
                [(forall-type? t1) todo]
                [(case-procedure-type? t0) todo]
                [(procedure-type? t0) todo]
                [(super-type? t0)
                  (cond [(and (super-type? t1) (super-type-lte t1)) =>
                          (lambda (lte?) (lte? t0 state))]
                        [else ((super-type-gte t0) t1 state)])]
                [(case-procedure-type? t0) todo]
                [else (and (equal? t0 t1) state)]))]))

  (export the-type-void)

  (define the-type-void (make-nominal-type '#:the-type-void))

  (define (%null #:obj #:env #:state) the-type-void)

  (define (%app obj env state)
    todo)

  (define (%var obj value #:env #:state)
    (contract (type? value) value)
    (contract (or (identifier? obj) (symbol? obj)) obj)
    value)

  (define (%vec obj env state)
    todo)

  (define (%lit obj #:env #:state)
    (let ([x (syntax->datum obj)])
      (if (or (number? x)
              (boolean? x)
              (string? x)
              (char? x)
              (bytevector? x)
              (fxvector? x)
              (flvector? x))
          (make-base-type x)
          (syntax-error obj "unknown literal"))))

  (export compile-type-expression)

  (define compile-type-expression
    (case-lambda
      [(obj) (compile-type-expression obj '())]
      [(obj env)
        (utilities:compile
          obj env
          #f
          %null
          %app
          %var
          %vec
          %lit)]))

  (record-type-equal-procedure (record-type-descriptor base-type)
    (lambda (a b e?)
      (e? (base-type-value a)
          (base-type-value b))))

  (record-type-equal-procedure (record-type-descriptor nominal-type)
    (lambda (a b e?)
      (e? (nominal-type-identifier a)
          (nominal-type-identifier b)))))
