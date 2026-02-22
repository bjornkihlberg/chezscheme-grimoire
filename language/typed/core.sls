#!chezscheme

(library (language typed core)
  (export :
          define-typed-syntax
          type-environment
          rho
          local-type-state
          eval-type-expression
          expand-typed-expression
          type>=)

  (import (chezscheme)
          (prefix (unification) unification:)
          (dbg))

  (meta define typed-expander)

  (meta define (primitive-type? t)
    (or (number? t)
        (boolean? t)
        (string? t)
        (bytevector? t)
        (char? t)
        (fxvector? t)
        (flvector? t)))

  (meta define (type? t)
    (or (primitive-type? t)
        (eq? t (void))
        (unification:var? t)))

  (meta define type-environment
    (make-parameter '()
      (lambda (type-environment)
        (if (and (list? type-environment) (for-all (lambda (x/t) (and (pair? x/t) (identifier? (car x/t)) (type? (cdr x/t)))) type-environment))
            type-environment
            (assertion-violationf
              'type-environment
              "expected association list of id/type but got ~s"
              type-environment)))))

  (meta define rho
    (make-parameter
      #f
      (lambda (rho)
        (if (or (not rho) (and (procedure? rho) (= (procedure-arity-mask rho) #b110)))
            rho
            (assertion-violationf
              'rho
              "expected #f or procedure with arity mask #b110 but got ~s"
              rho)))))

  (meta define local-type-state
    (make-parameter
      (unification:make-state)
      (lambda (local-type-state)
        (if (unification:state? local-type-state)
            local-type-state
            (assertion-violationf
              'local-type-state
              "expected (unification:state? local-type-state) but got ~s"
              local-type-state)))))

  (meta define (type>= t0 t1)
    (cond [else (unification:unify t0 t1 (local-type-state))]))

  (meta define (eval-type-expression expression)
    (define lookup (or (rho) (syntax-error expression "rho missing for expression")))
    (syntax-case expression (quote)
      [()                   todo]
      ['e (identifier? #'e) todo]
      [(e e* ... . es)      todo]
      [#(e* ...)            todo]
      [_
        (if (identifier? expression)
            (lookup expression)
            (let ([e (syntax->datum expression)])
              (if (primitive-type? e) e (syntax-error expression "unknown literal"))))]))

  (meta define (expand-typed-expression target-type code)
    (let ([lookup (or (rho) (syntax-error code "rho missing for code"))])
      (syntax-case code (quote)
        [()                   todo]
        ['e (identifier? #'e) todo]
        [(e e* ... . es)
          (cond [(and (identifier? #'e) (lookup #'e #'typed-expander)) =>
                  (lambda (m) (m target-type code))]
                [else todo])]
        [#(e* ...)            todo]
        [_
          (if (identifier? code)
              (cond [(assp (lambda (var) (free-identifier=? code var)) (type-environment)) =>
                      (lambda (var/var-type)
                        (cond [(type>= target-type (cdr var/var-type)) => (lambda (state) (values code state))]
                              [else (syntax-violation
                                      "type check"
                                      (format "expected ~s but got ~s in local variable" target-type (unification:walk (cdr var/var-type) (local-type-state)))
                                      code)]))]
                    [(lookup code #'type-environment) =>
                      (lambda (var-type) todo)]
                    [else (syntax-error code "untyped identifier")])
              (let ([e (syntax->datum code)])
                (if (primitive-type? e)
                    (cond [(type>= target-type e) => (lambda (state) (values code state))]
                          [else (syntax-violation
                                  "type check"
                                  (format "expected ~s but got" target-type)
                                  code)])
                    (syntax-error code "unknown literal"))))])))

  (define-syntax (: code)
    (lambda (lookup)
      (parameterize ([rho lookup])
        (syntax-case code ()
          [(_ texpr expr)
            (let-values ([(output-code state)
                            (expand-typed-expression
                              (eval-type-expression #'texpr)
                              #'expr)])
              (assert (unification:state? state))
              output-code)]))))

  (define-syntax (define-typed-syntax code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ (name type code) body body* ...)
          (let ()
            (unless (identifier? #'name) (syntax-error #'name "expected identifier but got"))
            (unless (identifier? #'code) (syntax-error #'code "expected identifier but got"))
            (unless (identifier? #'type) (syntax-error #'type "expected identifier but got"))
            (when (lookup #'name #'typed-expander) (syntax-error #'name "typed syntax already defined for"))
            #'(define-property name typed-expander (lambda (type code) body body* ...)))]))))
