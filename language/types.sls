#!chezscheme

(library (language types)
  (export compile-type-expression
          base-environment
          the-type-void
          the-type-number
          the-type-exact-number
          number
          integer
          pair
          ..)

  (import (chezscheme)
          (prefix (language types core) core:)
          (prefix (language utilities) utilities:)
          (prefix (unification) unification:)
          (only (utilities)
            option
            ~~>
            vector-for-all
            vector-fold-left)
          (dbg))

  (define (lookup id env)
    (contract (list? env) env)
    (cond [(and (identifier? id) (assp (~~> (free-identifier=? <> id)) env)) => cdr]
          [else #f]))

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

  (define the-type-tuple-identifier '#:type-tuple)

  (define (type-tuple? type)
    (and
      (core:super-type? type)
      (pair? (core:super-type-parameter type))
      (eq? (car (core:super-type-parameter type)) the-type-tuple-identifier)))

  (define (the-type-tuple items)
    (contract (vector? items) items)
    (contract (vector-for-all core:type? items) items)
    (core:super-type
      (lambda (t0 t1 state)
        (cond [(type-tuple? t1)
                (option ?
                  (vector-fold-left
                    (lambda (state t0 t1) (? ((core:type>= t0 t1) state)))
                    state
                    (cdr (core:super-type-parameter t0))
                    (cdr (core:super-type-parameter t1))))]
              [else #f]))
      `[parameter (,the-type-tuple-identifier . ,items)]))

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
        (contract (core:type? t0-a) t0-a)
        (contract (core:type? t0-b) t0-b)
        (contract (core:type? t1-a) t1-a)
        (contract (core:type? t1-b) t1-b)
        ((core:type>= t0-b t1-b) (? ((core:type>= t0-a t1-a) state))))))

  (define the-type-void (core:nominal-type '#:the-type-void))

  (define (for-all-macro code env local-env)
    (syntax-case code ()
      [(_ (var var* ...) type) (utilities:ensure-unique-identifiers #'(var var* ...))
        (let loop ([local-env local-env] [var/var-names '()] [vars #'(var var* ...)])
          (if (null? vars)
              (let ([result (compile-type-expression #'type env local-env)]
                    [var/var-names (reverse var/var-names)])
                (lambda (bindings)
                  (core:forall-type
                    (lambda () (result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (core:nominal-type (gensym (cdr x/n)))) acc)) bindings var/var-names)))
                    (lambda () (result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (unification:make-var (gensym (cdr x/n)))) acc)) bindings var/var-names))))))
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
          (lambda (bindings)
            (core:super-type
              type-pair-gte
              `[parameter ,(vector type-pair-identifier (t0 bindings) (t1 bindings))])))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s type type) but got" (datum m)) code)]))

  (define-syntax (.. code) (syntax-error code "misplaced aux keyword"))

  (define (lambda-macro code env local-env)
    (syntax-case code (..)
      [(_ (arg arg* ... ..) return)
        (let loop ([arg #'arg] [args #'(arg* ...)] [acc '()])
          (if (null? args)
              (let ([return-type (compile-type-expression #'return env local-env)]
                    [rest-type (compile-type-expression arg env local-env)])
                (lambda (bindings)
                  (core:procedure-type
                    (return-type bindings)
                    (let loop ([acc acc] [args '()])
                      (if (null? acc)
                          args
                          (loop (cdr acc)
                                (cons ((car acc) bindings)
                                      args))))
                    (rest-type bindings))))
              (loop (car args)
                    (cdr args)
                    (cons (compile-type-expression arg env local-env)
                          acc))))]
      [(_ (arg* ...) return)
        (let ([arg-types (map (~~> (compile-type-expression <> env local-env)) #'(arg* ...))]
              [return-type (compile-type-expression #'return env local-env)])
          (lambda (bindings)
            (core:procedure-type
              (return-type bindings)
              (map (~~> (<> bindings)) arg-types))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s (type ...) type) or (~s (type ... type ..) type) but got" (datum m) (datum m)) code)]))

  (define (case-lambda-macro code env local-env)
    (syntax-case code (..)
      [(m clause0 clause1 clause* ...)
        (let loop ([acc '()] [ns '()] [rs '()] [clauses #'(clause0 clause1 clause* ...)])
          (if (null? clauses)
              (lambda (bindings) (core:case-procedure-type (fold-left (lambda (cases f) (cons (f bindings) cases)) '() acc)))
              (let-values ([(arg-types rest-type ret-type)
                              (syntax-case (car clauses) (..)
                                [[(arg-type arg-type* ... ..) ret-type]
                                  (let ([arg-types (reverse #'(arg-type arg-type* ...))])
                                    (values (reverse (cdr arg-types)) (car arg-types) #'ret-type))]
                                [[(arg-type* ...) ret-type]
                                  (values #'(arg-type* ...) #f #'ret-type)]
                                [_ (syntax-violation (datum m) (format "expected ~s clause to be [(type ...) type] or [(type ... type ..) type] but got" (datum m)) (car clauses))])])
                (let ([n1 (length arg-types)])
                  (if (exists (lambda (n0 r) (if r (<= n0 n1) (= n0 n1))) ns rs)
                      (syntax-violation (datum m) "redundant clause" (car clauses))
                      (let ([ret-type (compile-type-expression ret-type env local-env)]
                            [arg-types (map (~~> (compile-type-expression <> env local-env)) arg-types)]
                            [rest-type (and rest-type (compile-type-expression rest-type env local-env))])
                        (loop (cons (lambda (bindings)
                                      (core:procedure-type
                                        (ret-type bindings)
                                        (map (~~> (<> bindings)) arg-types)
                                        (and rest-type (rest-type bindings))))
                                    acc)
                              (cons n1 ns)
                              (cons (not (not rest-type)) rs)
                              (cdr clauses))))))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s clause clause clause ...) but got" (datum m)) code)]))

  (define (exists-macro code env local-env)
    (syntax-case code (..)
      [(m (var var* ...) type) (utilities:ensure-unique-identifiers #'(var var* ...))
        (let loop ([local-env local-env] [var/var-names '()] [vars #'(var var* ...)])
          (if (null? vars)
              (let ([result (compile-type-expression #'type env local-env)]
                    [var/var-names (reverse var/var-names)])
                (lambda (bindings)
                  (core:exists-type
                    (lambda () (result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (core:nominal-type (gensym (cdr x/n)))) acc)) bindings var/var-names)))
                    (lambda () (result (fold-left (lambda (acc x/n) (cons (cons (car x/n) (unification:make-var (gensym (cdr x/n)))) acc)) bindings var/var-names))))))
              (loop (cons (cons (car vars) #f) local-env)
                    (cons (cons (car vars) (symbol->string (syntax->datum (car vars)))) var/var-names)
                    (cdr vars))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s (id id* ...) type) but got" (datum m)) code)]))

  (define base-environment
    `([,#'forall      . ,(utilities:make-expander for-all-macro)]
      [,#'exists      . ,(utilities:make-expander exists-macro)]
      [,#'lambda      . ,(utilities:make-expander lambda-macro)]
      [,#'case-lambda . ,(utilities:make-expander case-lambda-macro)]
      [,#'pair        . ,(utilities:make-expander pair)]
      [,#'number      . ,the-type-number]
      [,#'integer     . ,the-type-exact-number]))

  (define (%null #:code #:env #:local-env)
    (~~> the-type-void))

  (define (%app code #:env #:local-env)
    (syntax-error code "unexpected type expression"))

  (define (%var id value #:env #:local-env)
    (contract (identifier? id) id)
    (lambda (bindings)
      (let ([result (or (lookup id bindings) value)])
        (contract (core:type? result) result)
        result)))

  (define (%vec code env local-env)
    (syntax-case code ()
      [#(t* ...)
        (let ([ts (vector-map (~~> (compile-type-expression <> env local-env)) (list->vector #'(t* ...)))])
          (~~> (the-type-tuple (vector-map (lambda (t) (t <>)) ts))))]
      [_ (syntax-violation '%vec "unexpected vector literal" code)]))

  (define (%lit code #:env #:local-env)
    (let ([x (syntax->datum code)])
      (if (or (number? x)
              (boolean? x)
              (string? x)
              (char? x)
              (bytevector? x)
              (fxvector? x)
              (flvector? x))
          (let ([result (core:base-type x)])
            (~~> result))
          (syntax-error code "unknown literal"))))

  (define compile-type-expression
    (case-lambda
      [(code) (compile-type-expression code '())]
      [(code env) (compile-type-expression code env '())]
      [(code env local-env)
        (utilities:compile
          code env local-env
          %null
          %app
          %var
          %vec
          %lit)])))
