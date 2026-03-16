#!chezscheme

(library (language types)
  (export compile-type-expression
          base-environment
          the-type-void
          the-type-number
          number
          integer
          pair
          ..)

  (import (chezscheme)
          (prefix (language types core) core:)
          (prefix (language utilities) utilities:)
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
    (core:nominal-type
      '#:number
      number?
      #f))

  (define (the-type-tuple items)
    (core:nominal-type
      '#:tuple
      items
      #f))

  (define (the-type-pair fst snd)
    (core:nominal-type
      '#:pair
      (vector fst snd)
      #f))

  (define the-type-void (core:nominal-type '#:void #f #f))

  (define (for-all-macro code env local-env)
    (syntax-case code ()
      [(_ (var var* ...) type) (utilities:ensure-unique-identifiers #'(var var* ...))
        (let ([vars #'(var var* ...)])
          (let ([var-names (map (~~> (symbol->string (syntax->datum <>))) vars)]
                [body-type (compile-type-expression #'type env (append (map (~~> (cons <> #f)) vars) local-env))])
            (lambda (bindings)
              (core:forall-type
                (lambda ()
                  (body-type
                    (fold-left
                      (lambda (bindings var var-name)
                        (cons (cons var (core:nominal-type (gensym var-name) #f #f)) bindings))
                      bindings
                      vars
                      var-names)))
                (lambda ()
                  (body-type
                    (fold-left
                      (lambda (bindings var var-name)
                        (cons (cons var (gensym var-name)) bindings))
                      bindings
                      vars
                      var-names)))))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s (id id* ...) type) but got" (datum m)) code)]))

  (define (exists-macro code env local-env)
    (syntax-case code ()
      [(_ (var var* ...) type) (utilities:ensure-unique-identifiers #'(var var* ...))
        (let ([vars #'(var var* ...)])
          (let ([var-names (map (~~> (symbol->string (syntax->datum <>))) vars)]
                [body-type (compile-type-expression #'type env (append (map (~~> (cons <> #f)) vars) local-env))])
            (lambda (bindings)
              (core:exists-type
                (lambda ()
                  (body-type
                    (fold-left
                      (lambda (bindings var var-name)
                        (cons (cons var (core:nominal-type (gensym var-name) #f #f)) bindings))
                      bindings
                      vars
                      var-names)))
                (lambda ()
                  (body-type
                    (fold-left
                      (lambda (bindings var var-name)
                        (cons (cons var (gensym var-name)) bindings))
                      bindings
                      vars
                      var-names)))))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s (id id* ...) type) but got" (datum m)) code)]))

  (define number)
  (define integer)

  (define (pair code env local-env)
    (syntax-case code ()
      [(_ t0 t1)
        (let ([t0 (compile-type-expression #'t0 env local-env)]
              [t1 (compile-type-expression #'t1 env local-env)])
          (lambda (bindings)
            (the-type-pair
              (t0 bindings)
              (t1 bindings))))]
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

  (define (or-macro code env local-env)
    (syntax-case code (..)
      [(m type0 type1 type* ...)
        (let ([ts (map (~~> (compile-type-expression <> env local-env)) #'(type0 type1 type* ...))])
          (lambda (bindings)
            (core:one-of-type (map (~~> (<> bindings)) ts))))]
      [(m _ ...) (syntax-violation (datum m) (format "expected (~s type type type ...) but got" (datum m)) code)]))

  (define base-environment
    `([,#'for-all     . ,(utilities:make-expander for-all-macro)]
      [,#'exists      . ,(utilities:make-expander exists-macro)]
      [,#'lambda      . ,(utilities:make-expander lambda-macro)]
      [,#'case-lambda . ,(utilities:make-expander case-lambda-macro)]
      [,#'or          . ,(utilities:make-expander or-macro)]
      [,#'pair        . ,(utilities:make-expander pair)]
      [,#'number      . ,the-type-number]))

  (define (%null #:code #:env #:local-env)
    (~~> the-type-void))

  (define (%app code #:env #:local-env)
    (syntax-case code ()
      [(id _ ...) (identifier? #'id) (syntax-error #'id "unknown type constructor")]
      [_ (syntax-error code "unexpected type expression")]))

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
