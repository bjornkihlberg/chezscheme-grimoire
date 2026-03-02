#!chezscheme

(library (language types)
  (export compile-type-expression
          the-type-void
          the-type-number
          the-type-exact-number)

  (import (chezscheme)
          (prefix (language types core) core:)
          (prefix (language utilities) utilities:)
          (dbg))

  (define the-type-number
    (core:super-type
      (lambda (t state)
        (cond [(eq? t the-type-number) state]
              [(and (core:base-type? t)
                    (number? (core:base-type-value t)))
                state]
              [else #f]))))

  (define the-type-exact-number
    (core:super-type
      (lambda (t state)
        (cond [(and (core:base-type? t)
                    (number? (core:base-type-value t))
                    (exact? (core:base-type-value t)))
                state]
              [else #f]))
      `[lte . ,(lambda (t state)
                  (cond [(eq? t the-type-exact-number) state]
                        [(eq? t the-type-number) state]
                        [else #f]))]))

  (define the-type-void (core:nominal-type '#:the-type-void))

  (define (%null #:obj #:env #:state) the-type-void)

  (define (%app obj env state)
    todo)

  (define (%var obj value #:env #:state)
    (contract (core:type? value) value)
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
          (core:base-type x)
          (syntax-error obj "unknown literal"))))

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
          %lit)])))
