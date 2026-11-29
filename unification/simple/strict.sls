#!chezscheme

(library (unification simple strict)
  (export ==
          conde
          fresh
          run*
          success
          failure)

  (import (chezscheme)
          (unification simple core))

  (define (== x y)
    (lambda (state)
      (meta-cond [(zero? (optimize-level))
                    (unless (state? state)
                      (assertion-violationf
                        '==
                        "expected (state? state) but got ~s"
                        state))])
      (cond [(unify x y state) => list]
            [else '()])))

  (define disj
    (case-lambda
      [(x) x]
      [xs (lambda (s) (apply append (map (lambda (x) (x s)) xs)))]))

  (define conj
    (case-lambda
      [(x) x]
      [(x y) (lambda (s) (apply append (map y (x s))))]
      [(x . xs) (conj x (apply conj xs))]))

  (define-syntax conde
    (syntax-rules ()
      [(_ (g0 g0* ...) (g* g** ...) ...)
        (disj (conj g0 g0* ...)
              (conj g* g** ...) ...)]))

  (define-syntax (with-vars code)
    (syntax-case code ()
      [(_ (x x* ...) body)
        (begin
          (for-each
            (lambda (id) (unless (identifier? id) (syntax-error id "expected identifier? but got")))
            #'(x x* ...))
          (with-syntax ([(x-id x-id* ...) (map (lambda (id) (datum->syntax id (gensym (symbol->string (syntax->datum id))))) #'(x x* ...))])
            #'(let ([x (make-var 'x-id)] [x* (make-var 'x-id*)] ...) body)))]))

  (define-syntax fresh
    (syntax-rules ()
      [(_ (x x* ...) body body* ...)
        (with-vars (x x* ...)
          (conj body body* ...))]))

  (define-syntax run*
    (syntax-rules ()
      [(_ q e e* ...)
        (with-vars (q)
          (map
            (lambda (s) (walk q s))
            ((conj e e* ...) empty-state)))]))

  (define (success s) (list s))

  (define (failure s) '()))
