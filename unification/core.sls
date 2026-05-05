#!chezscheme

(library (unification core)
  (export make-var
          var?
          var-identifier
          initial-state
          state?
          walk
          unify
          imply)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (dbg))

  ; TODO finite domains
  ; TODO lookup-table in state?
  ; TODO walk and unify method for records
  ; TODO implication record and hash-set for implications?
  ; TODO state normalization?

  (module (make-var var? var-identifier)
    (define-record-type var
      [fields identifier]
      [protocol (lambda (new)
                  (lambda (identifier)
                    (force method-initialization)
                    (new identifier)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor var)
                      (lambda (a b e?) (e? (var-identifier a) (var-identifier b))))

                    (record-type-hash-procedure (record-type-descriptor var)
                      (lambda (r hash) (hash (var-identifier r))))

                    (record-writer (record-type-descriptor var)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#[var ")
                        (wr (var-identifier r) textual-output-port)
                        (put-char textual-output-port #\])))))))

  (module (make-state state? state-substitutions state-implications)
    (define-record-type state
      [fields substitutions implications]
      [protocol (lambda (new)
                  (rec make
                    (case-lambda
                      [() (make (hash-map) '())]
                      [(substitutions implications)
                        (force method-initialization)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (hash-map? substitutions))
                                      (hash-map-for-each substitutions
                                        (lambda (x y)
                                          (assert (var? x))
                                          (assert (not (equal? x y)))))
                                      (assert (list? implications))
                                      (for-each
                                        (lambda (implication)
                                          (assert (vector? implication))
                                          (assert (fx= (vector-length implication) 3))
                                          (let ([vars (vector-ref implication 0)]
                                                [antecedent (vector-ref implication 1)]
                                                [consequent (vector-ref implication 2)])
                                            (assert (hash-set? vars))
                                            (assert (fxpositive? (hash-set-size vars)))
                                            (hash-set-for-each vars (lambda (var) (assert (var? var))))
                                            (assert (procedure? antecedent))
                                            (assert (logbit? 1 (procedure-arity-mask antecedent)))
                                            (assert (procedure? consequent))
                                            (assert (logbit? 1 (procedure-arity-mask consequent)))))
                                        implications)])
                        (new substitutions implications)])))]
      [opaque #t])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor state)
                      (lambda (a b e?) (and (e? (state-substitutions a) (state-substitutions b))
                                            (e? (state-implications a) (state-implications b)))))))))

  (define initial-state (make-state))

  (define (extend-substitutions variable binding state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (var? variable))
                  (assert (not (equal? variable binding)))
                  (assert (state? state))
                  (when (var? binding) (assert (not (hash-map-lookup (state-substitutions state) binding))))])
    (if (var? binding)
        (make-state (hash-map-insert (state-substitutions state) (cons variable binding))
                    (map
                      (lambda (implication)
                        (if (hash-set-contains? (vector-ref implication 0) variable)
                            (vector-set/copy implication 0
                              (hash-set-fold (vector-ref implication 0) (hash-set)
                                (lambda (acc var)
                                  (if (equal? var variable)
                                      (hash-set-insert acc binding)
                                      (hash-set-insert acc var)))))
                            implication))
                      (state-implications state)))
        (let-values ([(triggered-implications untriggered-implications)
                        (partition
                          (lambda (implication) (hash-set-contains? (vector-ref implication 0) variable))
                          (state-implications state))])
          (let loop  ([triggered-implications triggered-implications]
                      [state (make-state (hash-map-insert (state-substitutions state) (cons variable binding)) untriggered-implications)])
            (meta-cond [(fx= (debug-level) 3) (when state (assert (state? state)))])
            (if (null? triggered-implications)
                state
                (and state
                  (let ([antecedent (vector-ref (car triggered-implications) 1)]
                        [consequent (vector-ref (car triggered-implications) 2)])
                    (let ([new-state (antecedent state)])
                      (cond [(not new-state) (loop (cdr triggered-implications) state)]
                            [(equal? new-state state) (loop (cdr triggered-implications) (consequent state))]
                            [else (loop (cdr triggered-implications)
                                        (make-state (state-substitutions state)
                                                    (cons (car triggered-implications)
                                                          (state-implications state))))])))))))))

  (define (walk e state)
    (meta-cond [(zero? (optimize-level))
                  (unless (state? state)
                    (assertion-violationf
                      'walk
                      "expected (state? state) but got ~s"
                      state))])
    (let loop ([e e])
      (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
            [(vector? e) (vector-map loop e)]
            [(and (var? e) (hash-map-lookup (state-substitutions state) e)) => (lambda (x/y) (loop (cdr x/y)))]
            [else e])))

  (define (unify x y state)
    (meta-cond [(zero? (optimize-level))
                  (when state
                    (unless (state? state)
                      (assertion-violationf
                        'unify
                        "expected (state? state) or #f but got ~s"
                        state)))])
    (and state
      (let ([x (walk x state)] [y (walk y state)])
        (cond [(var? x) (if (equal? x y) state (extend-substitutions x y state))]
              [(var? y) (extend-substitutions y x state)]
              [(and (pair? x) (pair? y))
                (cond [(unify (car x) (car y) state) => (lambda (state) (unify (cdr x) (cdr y) state))]
                      [else #f])]
              [(and (vector? x) (vector? y))
                (and (= (vector-length x) (vector-length y))
                  (let loop ([i (sub1 (vector-length x))] [state state])
                    (if (nonnegative? i)
                        (cond [(unify (vector-ref x i) (vector-ref y i) state) => (lambda (state) (loop (sub1 i) state))]
                              [else #f])
                        state)))]
              [else (and (equal? x y) state)]))))

  (define (imply vars antecedent consequent state)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-set? vars)
                    (assertion-violationf
                      'imply
                      "expected (hash-set? vars) but got ~s"
                      vars))
                  (unless (fxpositive? (hash-set-size vars))
                    (assertion-violationf
                      'imply
                      "expected (fxpositive? (hash-set-size vars)) but got ~s"
                      (hash-set-size vars)))
                  (hash-set-for-each vars
                    (lambda (var)
                      (unless (var? var)
                        (assertion-violationf
                          'imply
                          "expected (var? var) but got ~s"
                          var))))
                  (unless (procedure? antecedent)
                    (assertion-violationf
                      'imply
                      "expected (procedure? antecedent) but got ~s"
                      antecedent))
                  (unless (logbit? 1 (procedure-arity-mask antecedent))
                    (assertion-violation
                      'imply
                      "expected (logbit? 1 (procedure-arity-mask antecedent))"))
                  (unless (procedure? consequent)
                    (assertion-violationf
                      'imply
                      "expected (procedure? consequent) but got ~s"
                      consequent))
                  (unless (logbit? 1 (procedure-arity-mask consequent))
                    (assertion-violation
                      'imply
                      "expected (logbit? 1 (procedure-arity-mask consequent))"))
                  (when state
                    (unless (state? state)
                      (assertion-violationf
                        'imply
                        "expected (state? state) or #f but got ~s"
                        state)))])
    (and state
      (let ([xs (hash-set-fold vars (hash-set)
                  (lambda (acc var)
                    (let ([var (walk var state)])
                      (if (var? var)
                          (hash-set-insert acc var)
                          acc))))])
        (if (fx= (hash-set-size xs) (hash-set-size vars))
            (make-state (state-substitutions state)
                        (cons (vector xs antecedent consequent) (state-implications state)))
            (begin
              (meta-cond [(fx= (debug-level) 3) (assert (fx< (hash-set-size xs) (hash-set-size vars)))])
              (let ([new-state (antecedent state)])
                (cond [(not new-state) state]
                      [(equal? new-state state) (consequent state)]
                      [else
                        (meta-cond [(fx= (debug-level) 3) (assert (state? new-state))])
                        (meta-cond [(zero? (optimize-level))
                                      (unless (fxpositive? (hash-set-size xs))
                                        (assertion-violationf
                                          'imply
                                          "probably issue with missing variables in watch set, only got ~s"
                                          (hash-set->list vars)))])
                        (make-state (state-substitutions state)
                                    (cons (vector xs antecedent consequent)
                                          (state-implications state)))]))))))))
