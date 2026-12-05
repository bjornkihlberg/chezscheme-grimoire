#!chezscheme

(library (unification simple core)
  (export empty-state
          state?
          state-substitutions

          make-var
          var?
          var-id

          ground?-extension
          walk-extension
          unify-extension

          ground?
          walk
          unify)

  (import (chezscheme)
          (immutable-record)
          (dbg))

  (define-immutable-record (state substitutions)
    (lambda (new)
      (lambda (substitutions)
        (meta-cond [(= (debug-level) 3)
                      (assert (list? substitutions))
                      (for-each
                        (lambda (substitution)
                          (assert (pair? substitution))
                          (assert (var? (car substitution))))
                        substitutions)])
        (new substitutions))))

  (define (extend-state-substitutions x y state)
    (meta-cond [(= (debug-level) 3)
                  (assert (state? state))
                  (assert (var? x))
                  (assert (not (equal? x y)))
                  (assert (not (assoc x (state-substitutions state))))])
    (make-state (cons (cons x y) (state-substitutions state))))

  (define empty-state (make-state '()))

  (define-immutable-record (var id)
    (lambda (new)
      (case-lambda
        [() (new (gensym "tmp"))]
        [(id) (new id)])))

  (define ground?-extension
    (make-parameter (lambda (e #:ground?) #t)
      (lambda (ground?-extension)
        (meta-cond [(zero? (optimize-level))
                      (unless (procedure? ground?-extension)
                        (assertion-violationf
                          'ground?-extension
                          "expected (procedure? ground?-extension) but got ~s"
                          ground?-extension))
                      (unless (logbit? 2 (procedure-arity-mask ground?-extension))
                        (assertion-violation
                          'ground?-extension
                          "expected (logbit? 2 (procedure-arity-mask ground?-extension))"))])
        ground?-extension)))

  (define (ground? e)
    (let ([ground?-extension (ground?-extension)])
      (let loop ([e e])
        (cond [(var? e) #f]
              [(pair? e) (and (loop (car e)) (loop (cdr e)))]
              [(vector? e)
                (let for ([i (sub1 (vector-length e))])
                  (if (negative? i) #t (and (loop (vector-ref e i)) (for (sub1 i)))))]
              [else (ground?-extension e loop)]))))

  (define walk-extension
    (make-parameter (lambda (e #:walk) e)
      (lambda (walk-extension)
        (meta-cond [(zero? (optimize-level))
                      (unless (procedure? walk-extension)
                        (assertion-violationf
                          'walk-extension
                          "expected (procedure? walk-extension) but got ~s"
                          walk-extension))
                      (unless (logbit? 2 (procedure-arity-mask walk-extension))
                        (assertion-violation
                          'walk-extension
                          "expected (logbit? 2 (procedure-arity-mask walk-extension))"))])
        walk-extension)))

  (define (walk e state)
    (meta-cond [(zero? (optimize-level))
                  (unless (state? state)
                    (assertion-violationf
                      'walk
                      "expected (state? state) but got ~s"
                      state))])
    (let ([walk-extension (walk-extension)])
      (let loop ([e e])
        (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
              [(vector? e) (vector-map loop e)]
              [(and (var? e) (assoc e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
              [else (walk-extension e loop)]))))

  (define (default-unify-extension x y state #:unify) (and (equal? x y) state))

  (define unify-extension
    (make-parameter (lambda (x y state #:unify) (and (equal? x y) state))
      (lambda (unify-extension)
        (meta-cond [(zero? (optimize-level))
                      (unless (procedure? unify-extension)
                        (assertion-violationf
                          'unify-extension
                          "expected (procedure? unify-extension) but got ~s"
                          unify-extension))
                      (unless (logbit? 4 (procedure-arity-mask unify-extension))
                        (assertion-violation
                          'unify-extension
                          "expected (logbit? 4 (procedure-arity-mask unify-extension))"))])
        unify-extension)))

  (define (unify x y state)
    (meta-cond [(zero? (optimize-level))
                  (unless (state? state)
                    (assertion-violationf
                      'unify
                      "expected (state? state) but got ~s"
                      state))])
    (let ([x (walk x state)]
          [y (walk y state)]
          [unify-extension (unify-extension)])
      (cond [(and (var? x) (var? y) (equal? x y)) state]
            [(var? x) (extend-state-substitutions x y state)]
            [(var? y) (extend-state-substitutions y x state)]
            [(and (vector? x) (vector? y))
              (and (= (vector-length x) (vector-length y))
                (do ([i (sub1 (vector-length x)) (sub1 i)] [state state (unify (vector-ref x i) (vector-ref y i) state)])
                    ((or (not state) (negative? i)) state)))]
            [(and (pair? x) (pair? y))
              (let ([state (unify (car x) (car y) state)])
                (and state (unify (cdr x) (cdr y) state)))]
            [else (unify-extension x y state unify)]))))
