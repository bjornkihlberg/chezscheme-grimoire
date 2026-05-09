#!chezscheme

(library (unification core)
  (export type
          type?
          type-unifier
          type-predicate
          make-var
          var?
          var-identifier
          initial-state
          state?
          set-record-type-walk-method!
          walk
          type-of
          set-record-type-unify-method!
          unify
          imply)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (only (utilities) option ~>)
          (dbg))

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

  (module  (type type?)
    (define-record-type type
      [protocol (lambda (new)
                  (lambda ()
                    (force method-initialization)
                    (new)))])

    (define method-initialization
      (delay (begin (record-type-hash-procedure (record-type-descriptor type)
                      (lambda (r #:hash) (symbol-hash (record-type-uid (record-rtd r)))))))))

  (module  (make-state
            state?
            state-substitutions
            state-implications
            state-type-constraints)

    (define-record-type state
      [fields substitutions implications type-constraints]
      [protocol (lambda (new)
                  (rec make
                    (case-lambda
                      [() (make (hash-map) (hash-set) (hash-map))]
                      [(substitutions implications type-constraints)
                        (force method-initialization)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (hash-map? substitutions))
                                      (hash-map-for-each substitutions
                                        (lambda (x y)
                                          (assert (var? x))
                                          (assert (not (equal? x y)))))
                                      (assert (hash-set? implications))
                                      (hash-set-for-each implications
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
                                            (assert (logbit? 1 (procedure-arity-mask consequent))))))
                                      (assert (hash-map? type-constraints))
                                      (hash-map-for-each type-constraints
                                        (lambda (var type-constraint)
                                          (assert (var? var))
                                          (assert (type? type-constraint))
                                          (assert (not (hash-map-lookup substitutions var)))))])
                        (new substitutions implications type-constraints)])))]
      [opaque #t])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor state)
                      (lambda (a b e?) (and (e? (state-substitutions a) (state-substitutions b))
                                            (e? (state-implications a) (state-implications b))
                                            (e? (state-type-constraints a) (state-type-constraints b)))))))))

  (define initial-state (make-state))

  (define (state-variable-diff s0 s1)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (state? s0))
                  (assert (state? s1))])
    (~> (fold-left
          (lambda (vars x/y)
            (~> vars
                (if (hash-map-lookup (state-substitutions s0) (car x/y))
                    <>
                    (hash-set-insert <> (car x/y)))
                (if (and (var? (cdr x/y)) (not (hash-map-lookup (state-substitutions s0) (cdr x/y))))
                    (hash-set-insert <> (cdr x/y))
                    <>)))
          (hash-set)
          (hash-map->alist (state-substitutions s1)))
        (fold-left
          (lambda (vars x/t0)
            (cond [(hash-set-contains? vars (car x/t0)) vars]
                  [(hash-map-lookup (state-type-constraints s0) (car x/t0)) =>
                    (lambda (x/t1)
                      (if (equal? (cdr x/t0) (cdr x/t1))
                          vars
                          (hash-set-insert vars (car x/t0))))]
                  [else (hash-set-insert vars (car x/t0))]))
          <>
          (hash-map->alist (state-type-constraints s1)))
        (hash-set-fold (state-implications s1) <>
          (lambda (vars implication)
            (if (hash-set-contains? (state-implications s0) implication)
                vars
                (hash-set-union vars (vector-ref implication 0)))))))

  (define type-unifier
    (make-parameter (lambda (t0 t1) #f)
      (lambda (type-unifier)
        (meta-cond [(zero? (optimize-level))
                      (unless (procedure? type-unifier)
                        (assertion-violationf
                          'type-unifier
                          "expected (procedure? type-unifier) but got ~s"
                          type-unifier))
                      (unless (logbit? 2 (procedure-arity-mask type-unifier))
                        (assertion-violation
                          'type-unifier
                          "expected (logbit? 2 (procedure-arity-mask type-unifier))"))])
        type-unifier)))

  (define type-predicate
    (make-parameter (lambda (#:type #:object #:state) #f)
      (lambda (type-predicate)
        (meta-cond
          [(zero? (optimize-level))
            (unless (procedure? type-predicate)
              (assertion-violationf
                'type-predicate
                "expected (procedure? type-predicate) but got ~s"
                type-predicate))
            (unless (logbit? 3 (procedure-arity-mask type-predicate))
              (assertion-violation
                'type-predicate
                "expected (logbit? 3 (procedure-arity-mask type-predicate))"))
            (lambda (type object state)
              (assert (type? type))
              (assert (state? state))
              (let ([state (type-predicate type object state)])
                (when state (assert (state? state)))
                state))]
          [else type-predicate]))))

  (define (unify-types t0 t1)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t0))
                  (assert (type? t1))])
    ((type-unifier) t0 t1))

  (define (trigger-implications variable state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (var? variable))
                  (assert (state? state))])
    (let ([partitioned-implications
            (hash-set-fold (state-implications state) (cons '() (hash-set))
              (lambda (acc implication)
                (if (hash-set-contains? (vector-ref implication 0) variable)
                    (cons (cons implication (car acc))
                          (cdr acc))
                    (cons (car acc)
                          (hash-set-insert (cdr acc) implication)))))])
      (let ([triggered-implications (car partitioned-implications)]
            [untriggered-implications (cdr partitioned-implications)])
        (option ?
          (fold-left
            (lambda (state implication)
              (? (let* ([antecedent (vector-ref implication 1)]
                        [new-state (antecedent state)])
                  (cond [(not new-state) state]
                        [(equal? new-state state) (let ([consequent (vector-ref implication 2)]) (consequent state))]
                        [else (let ([vars (state-variable-diff state new-state)])
                                (make-state (state-substitutions state)
                                            (hash-set-insert (state-implications state) (vector-set/copy implication 0 vars))
                                            (state-type-constraints state)))]))))
            (make-state (state-substitutions state) untriggered-implications (state-type-constraints state))
            triggered-implications)))))

  (define (extend-substitutions variable binding state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (var? variable))
                  (assert (not (equal? variable binding)))
                  (assert (state? state))
                  (when (var? binding) (assert (not (hash-map-lookup (state-substitutions state) binding))))])
    (if (var? binding)
        (let ([type-constraints
                (let ([variable/type (hash-map-lookup (state-type-constraints state) variable)]
                      [binding/type (hash-map-lookup (state-type-constraints state) binding)])
                  (cond [(and variable/type binding/type)
                          (let ([type (unify-types (cdr variable/type) (cdr binding/type))])
                            (and type
                              (hash-map-insert
                                (hash-map-delete (state-type-constraints state) variable)
                                (cons binding type))))]
                        [variable/type
                          (hash-map-insert
                            (hash-map-delete (state-type-constraints state) variable)
                            (cons binding (cdr variable/type)))]
                        [binding/type (state-type-constraints state)]
                        [else (state-type-constraints state)]))])
          (and type-constraints
            (trigger-implications binding
              (make-state (hash-map-insert (state-substitutions state) (cons variable binding))
                          (hash-set-fold (state-implications state) (hash-set)
                            (lambda (acc implication)
                              (hash-set-insert acc
                                (if (hash-set-contains? (vector-ref implication 0) variable)
                                    (vector-set/copy implication 0
                                      (hash-set-fold (vector-ref implication 0) (hash-set)
                                        (lambda (acc var)
                                          (if (equal? var variable)
                                              (hash-set-insert acc binding)
                                              (hash-set-insert acc var)))))
                                    implication))))
                          type-constraints))))
        (let ([type-constraints
                (cond [(hash-map-lookup (state-type-constraints state) variable) =>
                        (lambda (variable/type)
                          (cond [((type-predicate) (cdr variable/type) binding state) =>
                                  (lambda (state) (hash-map-delete (state-type-constraints state) variable))]
                                [else #f]))]
                      [else (state-type-constraints state)])])
          (and type-constraints
            (trigger-implications variable
              (make-state (hash-map-insert (state-substitutions state) (cons variable binding))
                          (state-implications state)
                          type-constraints))))))

  (define record-type-walk-method-table
    (make-hashtable symbol-hash symbol=?))

  (define (set-record-type-walk-method! rtd walk-method)
    (meta-cond [(zero? (optimize-level))
                  (unless (record-type-descriptor? rtd)
                    (assertion-violationf
                      'set-record-type-walk-method!
                      "expected (record-type-descriptor? rtd) but got ~s"
                      rtd))
                  (unless (procedure? walk-method)
                    (assertion-violationf
                      'set-record-type-walk-method!
                      "expected (procedure? walk-method) but got ~s"
                      walk-method))
                  (unless (logbit? 2 (procedure-arity-mask walk-method))
                    (assertion-violation
                      'set-record-type-walk-method!
                      "expected (logbit? 2 (procedure-arity-mask walk-method))"))])
    (let ([rtd-uid/walk-method (symbol-hashtable-cell record-type-walk-method-table (record-type-uid rtd) #f)])
      (meta-cond [(zero? (optimize-level))
                    (when (cdr rtd-uid/walk-method)
                      (assertion-violationf
                        'set-record-type-walk-method!
                        "walk method for rtd ~s is already set"
                        rtd))])
      (set-cdr! rtd-uid/walk-method walk-method)))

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
            [(and (record? e) (symbol-hashtable-ref-cell record-type-walk-method-table (record-type-uid (record-rtd e)))) =>
              (lambda (rtd-uid/walk-method) ((cdr rtd-uid/walk-method) e loop))]
            [else e])))

  (define (type-of x t state)
    (meta-cond [(zero? (optimize-level))
                  (unless (type? t)
                    (assertion-violationf
                      'type-of
                      "expected (type? t) but got ~s"
                      t))
                  (when state
                    (unless (state? state)
                      (assertion-violationf
                        'type-of
                        "expected (state? state) or #f but got ~s"
                        state)))])
    (and state
      (let ([x (walk x state)])
        (if (var? x)
            (cond [(hash-map-lookup (state-type-constraints state) x) =>
                    (lambda (x/type)
                      (let ([new-type (unify-types (cdr x/type) t)])
                        (cond [(not new-type) #f]
                              [(equal? new-type (cdr x/type)) state]
                              [else (make-state (state-substitutions state)
                                                (state-implications state)
                                                (hash-map-insert (state-type-constraints state) (cons x new-type)))])))]
                  [else (trigger-implications x
                          (make-state (state-substitutions state)
                                      (state-implications state)
                                      (hash-map-insert (state-type-constraints state) (cons x t))))])
            ((type-predicate) t x state)))))

  (define (unify-method-case-hash x)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (pair? x))
                  (assert (symbol? (car x)))
                  (assert (symbol? (cdr x)))])
    (equal-hash x))

  (define (unify-method-case=? x y)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (pair? x))
                  (assert (pair? y))
                  (assert (symbol? (car x)))
                  (assert (symbol? (cdr x)))
                  (assert (symbol? (car y)))
                  (assert (symbol? (cdr y)))])
    (and
      (symbol=? (car x) (car y))
      (symbol=? (cdr x) (cdr y))))

  (define record-type-unify-method-table
    (make-hashtable unify-method-case-hash unify-method-case=?))

  (define (set-record-type-unify-method! t0-rtd t1-rtd unify-method)
    (meta-cond [(zero? (optimize-level))
                  (unless (record-type-descriptor? t0-rtd)
                    (assertion-violationf
                      'set-record-type-unify-method!
                      "expected (record-type-descriptor? t0-rtd) but got ~s"
                      t0-rtd))
                  (unless (record-type-descriptor? t1-rtd)
                    (assertion-violationf
                      'set-record-type-unify-method!
                      "expected (record-type-descriptor? t1-rtd) but got ~s"
                      t1-rtd))
                  (unless (procedure? unify-method)
                    (assertion-violationf
                      'set-record-type-unify-method!
                      "expected (procedure? unify-method) but got ~s"
                      unify-method))
                  (unless (logbit? 4 (procedure-arity-mask unify-method))
                    (assertion-violation
                      'set-record-type-unify-method!
                      "expected (logbit? 4 (procedure-arity-mask unify-method))"))])
    (let ([rtd-uid/unify-method (hashtable-cell
                                  record-type-unify-method-table
                                  (cons (record-type-uid t0-rtd)
                                        (record-type-uid t1-rtd))
                                  #f)])
      (meta-cond [(zero? (optimize-level))
                    (when (cdr rtd-uid/unify-method)
                      (assertion-violationf
                        'set-record-type-unify-method!
                        "unify method for (~s ~s) is already set"
                        t0-rtd
                        t1-rtd))])
      (set-cdr! rtd-uid/unify-method unify-method)))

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
              [(and (record? x) (record? y) (eq? (record-rtd x) (record-rtd y))
                (hashtable-ref-cell record-type-unify-method-table (cons (record-type-uid (record-rtd x)) (record-type-uid (record-rtd y))))) =>
                  (lambda (rtd-uid/unify-method) ((cdr rtd-uid/unify-method) x y state unify))]
              [else (and (equal? x y) state)]))))

  (define (imply antecedent consequent state)
    (meta-cond [(zero? (optimize-level))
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
      (let ([new-state (antecedent state)])
        (cond [(not new-state) state]
              [(equal? new-state state) (consequent state)]
              [else (let ([vars (state-variable-diff state new-state)])
                      (meta-cond [(fx= (debug-level) 3) (assert (fxpositive? (hash-set-size vars)))])
                      (make-state (state-substitutions state)
                                  (hash-set-insert (state-implications state) (vector vars antecedent consequent))
                                  (state-type-constraints state)))])))))
