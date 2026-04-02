#!chezscheme

(library (logic)
  (export make-logic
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
          observe
          logic-not)

  (import (chezscheme)
          (stream)
          (unification)
          (only (monad) <-)
          (match)
          (dbg))

  (define-record-type logic
    [fields computation]
    [protocol (lambda (new)
                (lambda (computation)
                  (meta-cond
                    [(fx= (debug-level) 3)
                      (assert (procedure? computation))
                      (assert (logbit? 1 (procedure-arity-mask computation)))
                      (new
                        (lambda (state) (assert (state? state))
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
                (assert (state? (cdr x/state)))
                (let ([logic (kleisli (car x/state))])
                  (assert (logic? logic))
                  ((logic-computation logic) (cdr x/state)))]
              [else ((logic-computation (kleisli (car x/state))) (cdr x/state))]))
          ((logic-computation logic) state)))))

  (define run-logic
    (case-lambda
      [(logic) (run-logic logic (make-state))]
      [(logic state)
        (meta-cond [(zero? (optimize-level))
                      (unless (logic? logic) (assertion-violationf 'run-logic "expected (logic? logic) but got ~s" logic))
                      (unless (state? state) (assertion-violationf 'run-logic "expected (state? state) but got ~s" state))])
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
          #'(let ([var (make-var 'var)] [var* (make-var 'var*)] ...)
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

  (define (== x y)
    (make-logic
      (lambda (state)
        (cond [(unify x y state) => (lambda (state) (stream (cons (void) state)))]
              [else (stream)]))))

  (define (observe x)
    (make-logic
      (lambda (state)
        (stream (cons (walk x state) state)))))

  (define (logic-not logic)
    (meta-cond [(zero? (optimize-level)) (unless (logic? logic) (assertion-violationf 'logic-not "expected (logic? logic) but got ~s" logic))])
    (make-logic
      (lambda (state)
        (if (stream-null? ((logic-computation logic) state))
            (stream (cons (void) state))
            (stream))))))
