#!chezscheme

(library (logic)
  (export logic-variable?
          make-logic
          logic-state
          logic-state?
          make-logic-state
          logic-state-equalities
          logic-state-disequalities
          logic?
          logic-computation
          logic-flat-map
          logic-pure
          logic-failure
          logic-alternative
          logic-interleave
          run-logic
          stream->logic
          fresh
          conde
          fair-conde
          (rename [logic-do logic])
          <-
          ==
          =/=
          observe
          logic-not)

  (import (chezscheme)
          (stream)
          (only (monad) <-)
          (match)
          (only (utilities) ~~>)
          (dbg))

  (define-record-type logic-variable
    [fields identifier])

  (define-record-type logic-state
    [fields equalities disequalities]
    [protocol (lambda (new)
                (lambda (equalities disequalities)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? equalities))
                                (for-each (lambda (equality)
                                            (assert (pair? equality))
                                            (assert (logic-variable? (car equality))))
                                          equalities)
                                (assert (list? disequalities))
                                (for-each (lambda (disequality-store)
                                            (assert (list? disequality-store))
                                            (for-each (lambda (disequality)
                                                        (assert (pair? disequality))
                                                        (assert (logic-variable? (car disequality))))
                                                      disequality-store))
                                          disequalities)])
                  (new equalities disequalities)))]
    [opaque #t])

  (define-record-type logic
    [fields computation]
    [protocol (lambda (new)
                (lambda (computation)
                  (meta-cond
                    [(fx= (debug-level) 3)
                      (assert (procedure? computation))
                      (assert (logbit? 1 (procedure-arity-mask computation)))
                      (new
                        (lambda (state) (assert (logic-state? state))
                          (let ([result (computation state)])
                            (assert (stream? result))
                            result)))]
                    [else (new computation)])))]
    [opaque #t])

  (define (logic-flat-map kleisli logic)
    (meta-cond [(zero? (optimize-level))
                  (unless (procedure? kleisli) (assertion-violationf 'logic-flat-map "expected (procedure? kleisli) but got ~s" kleisli))
                  (unless (logbit? 1 (procedure-arity-mask kleisli)) (assertion-violationf 'logic-flat-map "expected (logbit? 1 (procedure-arity-mask kleisli)) but got ~s" kleisli))
                  (unless (logic? logic) (assertion-violationf 'logic-flat-map "expected (logic? logic) but got ~s" logic))])
    (make-logic
      (lambda (state)
        (stream-flat-map
          (lambda (x/state)
            (meta-cond
              [(fx= (debug-level) 3)
                (assert (pair? x/state))
                (assert (logic-state? (cdr x/state)))
                (let ([logic (kleisli (car x/state))])
                  (assert (logic? logic))
                  ((logic-computation logic) (cdr x/state)))]
              [else ((logic-computation (kleisli (car x/state))) (cdr x/state))]))
          ((logic-computation logic) state)))))

  (define run-logic
    (case-lambda
      [(logic) (run-logic logic (make-logic-state '() '()))]
      [(logic state)
        (meta-cond [(zero? (optimize-level))
                      (unless (logic? logic) (assertion-violationf 'run-logic "expected (logic? logic) but got ~s" logic))
                      (unless (logic-state? state) (assertion-violationf 'run-logic "expected (logic-state? state) but got ~s" state))])
        (stream-map car ((logic-computation logic) state))]))

  (define (stream->logic stream)
    (meta-cond [(zero? (optimize-level)) (unless (stream? stream) (assertion-violationf 'stream->logic "expected (stream? stream) but got ~s" stream))])
    (make-logic (lambda (state) (stream-map (lambda (x) (cons x state)) stream))))

  (define (logic-pure x) (stream->logic (stream x)))

  (define logic-failure (stream->logic (stream)))

  (define logic-alternative
    (case-lambda
      [() logic-failure]
      [(logic)
        (meta-cond [(zero? (optimize-level)) (unless (logic? logic) (assertion-violationf 'logic-alternative "expected (logic? logic) but got ~s" logic))])
        logic]
      [logics
        (meta-cond [(zero? (optimize-level))
                      (for-each (lambda (logic) (unless (logic? logic) (assertion-violationf 'logic-alternative "expected (logic? logic) but got ~s" logic)))
                                logics)])
        (make-logic
          (lambda (state)
            (apply stream-append (map (lambda (logic) ((logic-computation logic) state)) logics))))]))

  (define logic-interleave
    (case-lambda
      [() logic-failure]
      [(logic)
        (meta-cond [(zero? (optimize-level)) (unless (logic? logic) (assertion-violationf 'logic-interleave "expected (logic? logic) but got ~s" logic))])
        logic]
      [logics
        (meta-cond [(zero? (optimize-level))
                      (for-each (lambda (logic) (unless (logic? logic) (assertion-violationf 'logic-interleave "expected (logic? logic) but got ~s" logic)))
                                logics)])
        (make-logic
          (lambda (state)
            (apply stream-interleave (map (lambda (logic) ((logic-computation logic) state)) logics))))]))

  (define-syntax (fresh code)
    (syntax-case code ()
      [(_ (var var* ...) body body* ...)
        (begin
          (for-each (lambda (var) (unless (identifier? var) (syntax-violation 'fresh "expected identifiers but got" code var)))
                    #'(var var* ...))
          (let loop ([var #'var] [vars #'(var* ...)])
            (unless (null? vars)
              (for-each (lambda (v) (when (free-identifier=? v var) (syntax-violation 'fresh "expected unique identifiers but found duplicate" code v)))
                        vars)
              (loop (car vars) (cdr vars))))
          #'(let ([var (make-logic-variable 'var)] [var* (make-logic-variable 'var*)] ...)
              body body* ...))]))

  (define-syntax conde
    (syntax-rules ()
      [(_ [e* ...] ...)
        (logic-alternative (logic-do e* ...) ...)]))

  (define-syntax fair-conde
    (syntax-rules ()
      [(_ [e* ...] ...)
        (logic-interleave (logic-do e* ...) ...)]))

  (define-syntax logic-do
    (syntax-rules (<- let let* letrec let-values let*-values fresh)
      [(_ body) body]

      [(_ (<- p mx) body body* ...)
        (logic-flat-map (lambda (x) (match x [p (logic-do body body* ...)] [_ logic-failure])) mx)]

      [(_ (let name binding* ...) body body* ...)
        (identifier? #'name)
        (let name (binding* ...) (logic-do body body* ...))]

      [(_ (binding-form binding binding* ...) body body* ...)
        (or (free-identifier=? #'binding-form #'let)
            (free-identifier=? #'binding-form #'let*)
            (free-identifier=? #'binding-form #'letrec)
            (free-identifier=? #'binding-form #'let-values)
            (free-identifier=? #'binding-form #'let*-values)
            (free-identifier=? #'binding-form #'fresh))
        (binding-form (binding binding* ...) (logic-do body body* ...))]

      [(_ mx body body* ...)
        (logic-flat-map (lambda (x) (logic-do body body* ...)) mx)]))

  (define (walk x substitutions)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (list? substitutions))
                  (for-each (lambda (substitution)
                              (assert (pair? substitution))
                              (assert (logic-variable? (car substitution))))
                            substitutions)])
    (let loop ([x x])
      (cond [(and (logic-variable? x) (assoc x substitutions)) => (~~> (loop (cdr <>)))]
            [(pair? x) (cons (loop (car x)) (loop (cdr x)))]
            [(vector? x) (vector-map loop x)]
            [else x])))

  (define (unify x y substitutions)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (list? substitutions))
                  (for-each (lambda (substitution)
                              (assert (pair? substitution))
                              (assert (logic-variable? (car substitution))))
                            substitutions)])
    (let ([x (walk x substitutions)]
          [y (walk y substitutions)])
      (cond [(and (logic-variable? x) (logic-variable? y) (equal? x y)) substitutions]
            [(logic-variable? x) (cons (cons x y) substitutions)]
            [(logic-variable? y) (cons (cons y x) substitutions)]
            [(and (pair? x) (pair? y))
              (let ([substitutions (unify (car x) (car y) substitutions)])
                (and substitutions (unify (cdr x) (cdr y) substitutions)))]
            [(and (vector? x) (vector? y))
              (and (= (vector-length x) (vector-length y))
                (do ([i (fx1- (vector-length x)) (fx1- i)] [substitutions substitutions (unify (vector-ref x i) (vector-ref y i) substitutions)])
                    ((or (not substitutions) (fxnegative? i)) substitutions)))]
            [else (and (equal? x y) substitutions)])))

  (define (unify* alist-x/y substitutions)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (list? alist-x/y))
                  (for-each (lambda (x/y) (assert (pair? x/y))) alist-x/y)])
    (if (null? alist-x/y)
        substitutions
        (let ([substitutions (unify (caar alist-x/y) (cdar alist-x/y) substitutions)])
          (and substitutions (unify* (cdr alist-x/y) substitutions)))))

  (define (new-extensions ss-new ss-old)
    (let loop ([acc '()] [ss-new ss-new])
      (if (eq? ss-new ss-old)
          acc
          (loop (cons (car ss-new) acc)
                (cdr ss-new)))))

  (define (add-disequality-store new-disequality-store old-disequalities)
    (if (exists (lambda (old-disequality-store)
                  (for-all (lambda (x) (member x new-disequality-store)) old-disequality-store))
                old-disequalities)
        old-disequalities
        (cons new-disequality-store
              (remp (lambda (old-disequality-store)
                      (for-all (lambda (x) (member x old-disequality-store)) new-disequality-store))
                    old-disequalities))))

  (define (internal== x y)
    (make-logic
      (lambda (state)
        (cond [(unify x y (logic-state-equalities state)) =>
                (lambda (substitutions)
                  (if (eq? substitutions (logic-state-equalities state))
                      (stream (cons (void) state))
                      (let loop ([disequalities (logic-state-disequalities state)] [acc '()])
                        (if (null? disequalities)
                            (stream (cons (void) (make-logic-state substitutions acc)))
                            (cond [(unify* (car disequalities) substitutions) =>
                                    (lambda (new-substitutions)
                                      (let ([new-disequality-store (new-extensions new-substitutions substitutions)])
                                        (if (null? new-disequality-store)
                                            (stream)
                                            (loop (cdr disequalities) (add-disequality-store new-disequality-store acc)))))]
                                  [else (loop (cdr disequalities) acc)])))))]
              [else (stream)]))))

  (define (== x y)
    (logic-do
      (<- x:t (logic-type-of x))
      (<- y:t (logic-type-of y))
      (internal== x y)
      (internal== x:t y:t)))

  (define (=/= x y)
    (make-logic
      (lambda (state)
        (let ([old-substitutions (logic-state-equalities state)])
          (cond [(unify x y old-substitutions) =>
                  (lambda (new-substitutions)
                    (if (eq? new-substitutions old-substitutions)
                        (stream)
                        (stream (cons (void)
                                      (make-logic-state
                                        old-substitutions
                                        (add-disequality-store
                                          (new-extensions new-substitutions old-substitutions)
                                          (logic-state-disequalities state)))))))]
              [else (stream (cons (void) state))])))))

  (define-syntax type-of-identifier (identifier-syntax '#:type-of))

  (export logic-type-of
          type-type
          pair-type
          vector-type
          exact-positive-type
          exact-zero-type
          exact-negative-type)

  (define (type-type universe)
    (assert (fixnum? universe))
    (assert (fxnonnegative? universe))
    `#(#:type-type ,universe))

  (define (pair-type x y) `#(#:pair-type ,x ,y))
  (define (vector-type items)
    (assert (vector? items))
    `#(#:vector-type ,items))

  (define-syntax exact-positive-type (identifier-syntax '#:exact-positive-type))
  (define-syntax exact-zero-type (identifier-syntax '#:exact-zero-type))
  (define-syntax exact-negative-type (identifier-syntax '#:exact-negative-type))

  (define (logic-type-of x)
    (logic-do
      (<- x (observe x))
      (logic-pure
        (let logic-type-of ([x x])
          (cond [(logic-variable? x) (make-logic-variable (cons type-of-identifier (logic-variable-identifier x)))]
                [(symbol? x)
                  (cond [(eq? x exact-positive-type) (type-type 0)]
                        [(eq? x exact-zero-type) (type-type 0)]
                        [(eq? x exact-negative-type) (type-type 0)]
                        [else todo])]
                [(number? x)
                  (if (exact? x)
                      (cond [(positive? x) exact-positive-type]
                            [(negative? x) exact-negative-type]
                            [else exact-zero-type])
                      (cond [(positive? x) todo]
                            [(negative? x) todo]
                            [else todo]))]
                [(string? x) todo]
                [(char? x) todo]
                [(boolean? x) todo]
                [(fxvector? x) todo]
                [(flvector? x) todo]
                [(bytevector? x) todo]
                [(null? x) todo]
                [(pair? x) (pair-type (logic-type-of (car x)) (logic-type-of (cdr x)))]
                [(vector? x) (vector-type (vector-map logic-type-of x))]
                [else (dbg x) todo])))))

  (define (observe x)
    (make-logic
      (lambda (state)
        (stream (cons (walk x (logic-state-equalities state)) state)))))

  (define (logic-not logic)
    (meta-cond [(zero? (optimize-level)) (unless (logic? logic) (assertion-violationf 'logic-not "expected (logic? logic) but got ~s" logic))])
    (make-logic
      (lambda (state)
        (if (stream-null? ((logic-computation logic) state))
            (stream (cons (void) state))
            (stream)))))

  (record-type-equal-procedure (record-type-descriptor logic-variable)
    (lambda (a b e?) (e? (logic-variable-identifier a) (logic-variable-identifier b))))

  (record-writer (record-type-descriptor logic-variable)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[logic-variable ")
      (wr (logic-variable-identifier r) textual-output-port)
      (put-char textual-output-port #\]))))
