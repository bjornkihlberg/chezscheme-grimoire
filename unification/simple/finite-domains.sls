#!chezscheme

(library (unification simple finite-domains)
  (export ==
          in
          conde
          fresh
          run*
          success
          failure)

  (import (chezscheme)
          (rename (unification simple finite-domains core)
            [in member-of])
          (hash-set)
          (hash-map)
          (dbg))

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

  (define in
    (case-lambda
      [(x) failure]
      [(x y) (== x y)]
      [(x . ys)
        (if (or (pair? x) (not (var? x)) (exists (lambda (y) (or (pair? y) (var? y))) ys))
            (lambda (s) (fold-left (lambda (acc y) (cond [(unify x y s) => (lambda (s) (cons s acc))] [else acc])) '() ys))
            (lambda (s)
              (meta-cond [(fx= (debug-level) 3)
                            (assert (var? x))
                            (for-each
                              (lambda (y)
                                (assert (not (pair? y)))
                                (assert (not (var? y))))
                              ys)])
              (cond [(member-of x (apply hash-set ys) s) => list]
                    [else '()])))]))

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
          (apply append
            (map
              (lambda (s)
                (let ([x (walk q s)])
                  (cond [(and (var? x) (hash-map-lookup (state-domains s) x)) => (lambda (x/domain) (hash-set->list (cdr x/domain)))]
                        [else (list x)])))
            ((conj e e* ...) empty-state))))]))

  (define (success s) (list s))

  (define (failure s) '()))
