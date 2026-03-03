#!chezscheme

(library (language types)
  (export compile-type-expression
          base-environment
          the-type-void
          the-type-number
          the-type-exact-number
          number
          integer
          pair)

  (import (chezscheme)
          (prefix (language types core) core:)
          (prefix (language utilities) utilities:)
          (prefix (unification) unification:)
          (only (utilities) option)
          (dbg))

  (define-syntax ->
    (syntax-rules ()
      [(_ (var) body* ... body) (lambda (var) body* ... body)]
      [(_ (var var+ ...) body* ... body) (-> (var) (-> (var+ ...) body* ... body))]))

  (define (lookup id env)
    (contract (list? env) env)
    (cond [(and (identifier? id) (assp (lambda (x) (free-identifier=? x id)) env)) => cdr]
          [else #f]))

  (define (type? t)
    (or (core:type? t)
        (unification:var? t)))

  (define the-type-number
    (core:super-type
      (lambda (#:self t state)
        (cond [(eq? t the-type-number) state]
              [(and (core:base-type? t)
                    (number? (core:base-type-value t)))
                state]
              [else #f]))))

  (define the-type-exact-number
    (core:super-type
      (lambda (#:self t state)
        (cond [(and (core:base-type? t)
                    (number? (core:base-type-value t))
                    (exact? (core:base-type-value t)))
                state]
              [else #f]))
      `[lte ,(lambda (#:self t state)
                (cond [(eq? t the-type-exact-number) state]
                      [(eq? t the-type-number) state]
                      [else #f]))]))

  (define type-pair-identifier '#:type-pair)

  (define (type-pair-gte self t state)
    (option ?
      (? (core:super-type? t))
      (? (vector? (core:super-type-parameter t)))
      (? (>= (vector-length (core:super-type-parameter t)) 1))
      (? (eq? (vector-ref (core:super-type-parameter t) 0) type-pair-identifier))
      (contract (= (vector-length (core:super-type-parameter t)) 3)
                (core:super-type-parameter t))
      (let ([t0-a (vector-ref (core:super-type-parameter self) 1)]
            [t0-b (vector-ref (core:super-type-parameter self) 2)]
            [t1-a (vector-ref (core:super-type-parameter t) 1)]
            [t1-b (vector-ref (core:super-type-parameter t) 2)])
        (contract (type? t0-a) t0-a)
        (contract (type? t0-b) t0-b)
        (contract (type? t1-a) t1-a)
        (contract (type? t1-b) t1-b)
        (core:type>= t0-b t1-b (? (core:type>= t0-a t1-a state))))))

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

  (define number)
  (define integer)

  (define (pair code env local-env)
    (syntax-case code ()
      [(_ t0 t1)
        (let ([t0 (compile-type-expression #'t0 env local-env)]
              [t1 (compile-type-expression #'t1 env local-env)])
          (-> (bindings state)
              (core:super-type
                type-pair-gte
                `[parameter ,(vector type-pair-identifier ((t0 bindings) state) ((t1 bindings) state))])))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s type type) but got" (datum m)) code)]))

  (define base-environment
    `([,#'=>      . ,(utilities:make-expander for-all-macro)]
      [,#'pair    . ,(utilities:make-expander pair)]
      [,#'number  . ,the-type-number]
      [,#'integer . ,the-type-exact-number]))

  (define (%null #:code #:env #:local-env)
    (-> (#:_ #:_) the-type-void))

  (define (%app code #:env #:local-env)
    (syntax-error code "unexpected procedure application"))

  (define (%var id value #:env #:local-env)
    (contract (identifier? id) id)
    (-> (bindings #:_)
      (let ([result (or (lookup id bindings) value)])
        (contract (type? result) result)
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
