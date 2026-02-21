#!chezscheme

(library (language typed)
  (export :)

  (import (chezscheme)
          (prefix (unification) unification:)
          (dbg))

  (meta define typed-macro-expander)

  (meta define type-environment)

  (meta define rho (make-parameter #f))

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

  (meta define (primitive-type? t)
    (or (number? t)
        (boolean? t)
        (string? t)
        (bytevector? t)
        (char? t)
        (fxvector? t)
        (flvector? t)))

  (meta define (type? t)
    (primitive-type? t))

  (meta define (type>=? t0 t1)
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
              (if (primitive-type? e) e (syntax-error "unknown literal" expression))))]))

  (meta define (type-check-expression expected-type code)
    (let ([lookup (or (rho) (syntax-error code "rho missing for code"))])
      (syntax-case code (quote)
        [()                   todo]
        ['e (identifier? #'e) todo]
        [(e e* ... . es)      todo]
        [#(e* ...)            todo]
        [_
          (if (identifier? code)
              todo
              (let ([e (syntax->datum code)])
                (if (primitive-type? e)
                    (cond [(type>=? expected-type e) => (lambda (state) (values code state))]
                          [else (syntax-violation
                                  "type check"
                                  (format "expected ~s but got" expected-type)
                                  code)])
                    (syntax-error "unknown literal" code))))])))

  (define-syntax (: code)
    (lambda (lookup)
      (parameterize ([rho lookup])
        (syntax-case code ()
          [(_ texpr expr)
            (let-values ([(output-code state)
                            (type-check-expression
                              (eval-type-expression #'texpr)
                              #'expr)])
              (assert (or (boolean? state) (unification:state? state)))
              output-code)])))))
