#!chezscheme

(library (language typed)
  (export :)

  (import (chezscheme)
          (prefix (unification) unification:)
          (dbg))

  (meta define typed-macro-expander)

  (meta define type-environment)

  (meta define rho (make-parameter #f))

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

  (meta define (type>=? local-type-environment t0 t1)
    (cond [else (and (equal? t0 t1) local-type-environment)]))

  (meta define (eval-type-expression expression)
    (define lookup (or (rho) (syntax-error expression "rho missing for expression")))
    (syntax-case expression (quote)
      [()                   todo]
      ['e (identifier? #'e) todo]
      [(e e* ... . es)      todo]
      [#(e* ...)            todo]
      [_
        (if (identifier? expression)
            todo
            (let ([e (syntax->datum expression)])
              (if (primitive-type? e) e (syntax-error "unknown literal" expression))))]))

  (meta define (type-check-expression local-type-environment expected-type expression)
    (define lookup (or (rho) (syntax-error expression "rho missing for expression")))
    (syntax-case expression (quote)
      [()                   todo]
      ['e (identifier? #'e) todo]
      [(e e* ... . es)      todo]
      [#(e* ...)            todo]
      [_
        (if (identifier? expression)
            todo
            (let ([e (syntax->datum expression)])
              (if (primitive-type? e)
                  (cond [(type>=? local-type-environment expected-type e) =>
                          (lambda (local-type-environment)
                            (assert (unification:state? local-type-environment))
                            (values expression local-type-environment))]
                        [else (syntax-violation
                                "type check"
                                (format "expected ~s but got" expected-type)
                                expression)])
                  (syntax-error "unknown literal" expression))))]))

  (define-syntax (: code)
    (lambda (lookup)
      (parameterize ([rho lookup])
        (syntax-case code ()
          [(_ texpr expr)
            (let-values ([(output-code local-type-environment)
                            (type-check-expression
                              (unification:make-state)
                              (eval-type-expression #'texpr)
                              #'expr)])
              (assert (unification:state? local-type-environment))
              output-code)])))))
