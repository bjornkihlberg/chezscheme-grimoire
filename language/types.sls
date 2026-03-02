#!chezscheme

(library (language types)
  (export compile-type-expression
          base-environment
          the-type-void
          the-type-number
          the-type-exact-number)

  (import (chezscheme)
          (prefix (language types core) core:)
          (prefix (language utilities) utilities:)
          (prefix (unification) unification:)
          (dbg))

  (define-syntax ->
    (syntax-rules ()
      [(_ (var) body* ... body) (lambda (var) body* ... body)]
      [(_ (var var+ ...) body* ... body) (-> (var) (-> (var+ ...) body* ... body))]))

  (define (lookup id env)
    (contract (list? env) env)
    (cond [(and (identifier? id) (assp (lambda (x) (free-identifier=? x id)) env)) => cdr]
          [else #f]))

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

  (define (for-all-macro code env local-env)
    (syntax-case code ()
      [(_ (var var* ...) type) (utilities:ensure-unique-identifiers #'(var var* ...))
        (let loop ([local-env local-env] [var/var-names '()] [vars #'(var var* ...)])
          (if (null? vars)
              (let ([result (compile-type-expression #'type env local-env)]
                    [var/var-names (reverse var/var-names)])
                (-> (bindings state)
                    (core:forall-type
                      (lambda () ((result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (core:nominal-type (gensym (cdr x/n)))) acc)) bindings var/var-names)) state))
                      (lambda () ((result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (unification:make-var (gensym (cdr x/n)))) acc)) bindings var/var-names)) state)))))
              (loop (cons (cons (car vars) #f) local-env)
                    (cons (cons (car vars) (symbol->string (syntax->datum (car vars)))) var/var-names)
                    (cdr vars))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s (id id* ...) type) but got" (datum m)) code)]))

  (define base-environment
    `([,#'=> . ,(utilities:make-expander for-all-macro)]))

  (define (%null #:obj #:env #:local-env)
    (-> (#:_ #:_) the-type-void))

  (define (%app #:obj #:env #:local-env)
    (-> (#:_ #:_) todo))

  (define (%var id value #:env #:local-env)
    (contract (identifier? id) id)
    (-> (bindings #:_)
      (let ([result (or (lookup id bindings) value)])
        (contract (or (core:type? result)
                      (unification:var? result))
                  result)
        result)))

  (define (%vec obj env #:local-env)
    (-> (#:_ #:_) todo))

  (define (%lit obj #:env #:local-env)
    (let ([x (syntax->datum obj)])
      (if (or (number? x)
              (boolean? x)
              (string? x)
              (char? x)
              (bytevector? x)
              (fxvector? x)
              (flvector? x))
          (let ([result (core:base-type x)])
            (-> (#:_ #:_) result))
          (syntax-error obj "unknown literal"))))

  (define compile-type-expression
    (case-lambda
      [(obj) (compile-type-expression obj '())]
      [(obj env) (compile-type-expression obj env '())]
      [(obj env local-env)
        (utilities:compile
          obj env local-env
          %null
          %app
          %var
          %vec
          %lit)])))
