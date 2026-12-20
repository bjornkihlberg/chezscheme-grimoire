#!chezscheme

(library (unification simple finite-domains core)
  (export empty-state
          state?
          state-substitutions
          state-domains

          make-var
          var?
          var-id

          walk
          unify
          in)

  (import (chezscheme)
          (immutable-record)
          (hash-set)
          (hash-map)
          (dbg))

  (define-immutable-record (state substitutions domains)
    (lambda (new)
      (lambda (substitutions domains)
        (meta-cond [(= (debug-level) 3)
                      (assert (list? substitutions))
                      (for-each
                        (lambda (substitution)
                          (assert (pair? substitution))
                          (assert (var? (car substitution))))
                        substitutions)
                      (assert (hash-map? domains))
                      (hash-map-for-each
                        domains
                        (lambda (var domain)
                          (assert (var? var))
                          (assert (not (assoc var substitutions)))
                          (assert (hash-set? domain))
                          (assert (>= (hash-set-size domain) 2))
                          (hash-set-for-each domain
                            (lambda (element)
                              (assert (not (var? element)))
                              (assert (not (pair? element)))))))])
        (new substitutions domains))))

  (define empty-state (make-state '() (hash-map)))

  (define-immutable-record (var id))

  (define (walk e state)
    (meta-cond [(zero? (optimize-level))
                  (unless (state? state)
                    (assertion-violationf
                      'walk
                      "expected (state? state) but got ~s"
                      state))])
    (let loop ([e e])
      (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
            [(and (var? e) (assoc e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
            [else e])))

  (define (hash-set-intersect hs0 hs1)
    (if (< (hash-set-size hs0) (hash-set-size hs1))
        (hash-set-fold hs0 (hash-set)
          (lambda (acc item)
            (if (hash-set-contains? hs1 item)
                (hash-set-insert acc item)
                acc)))
        (hash-set-fold hs1 (hash-set)
          (lambda (acc item)
            (if (hash-set-contains? hs0 item)
                (hash-set-insert acc item)
                acc)))))

  (define (unify x y state)
    (meta-cond [(zero? (optimize-level))
                  (unless (state? state)
                    (assertion-violationf
                      'unify
                      "expected (state? state) but got ~s"
                      state))])
    (let unify ([x x] [y y] [state state])
      (let loop ([x (walk x state)] [y (walk y state)])
        (cond [(and (var? x) (var? y))
                (if (equal? x y)
                    state
                    (cond [(hash-map-lookup (state-domains state) x) =>
                            (lambda (x/domain)
                              (cond [(hash-map-lookup (state-domains state) y) =>
                                      (lambda (y/domain)
                                        (let ([domain (hash-set-intersect (cdr x/domain) (cdr y/domain))])
                                          (and (positive? (hash-set-size domain))
                                            (if (= (hash-set-size domain) 1)
                                                (let ([item (car (hash-set->list domain))])
                                                  (make-state `([,x . ,item] [,y . ,item] ,@(state-substitutions state)) (hash-map-delete (state-domains state) x y)))
                                                (make-state `([,x . ,y] ,@(state-substitutions state)) (hash-map-insert (hash-map-delete (state-domains state) x) `[,y . ,domain]))))))]
                                    [else (make-state `([,x . ,y] ,@(state-substitutions state)) (hash-map-insert (hash-map-delete (state-domains state) x) `[,y . ,(cdr x/domain)]))]))]
                          [else (make-state `([,x . ,y] ,@(state-substitutions state)) (state-domains state))]))]
              [(var? x)
                (cond [(hash-map-lookup (state-domains state) x) =>
                        (lambda (x/domain)
                          (and (not (pair? y)) (hash-set-contains? (cdr x/domain) y)
                            (make-state `([,x . ,y] ,@(state-substitutions state)) (hash-map-delete (state-domains state) x))))]
                      [else (make-state `([,x . ,y] ,@(state-substitutions state)) (state-domains state))])]
              [(var? y)
                (cond [(hash-map-lookup (state-domains state) y) =>
                        (lambda (y/domain)
                          (and (not (pair? x)) (hash-set-contains? (cdr y/domain) x)
                            (make-state `([,y . ,x] ,@(state-substitutions state)) (hash-map-delete (state-domains state) y))))]
                      [else (make-state `([,y . ,x] ,@(state-substitutions state)) (state-domains state))])]
              [(and (pair? x) (pair? y))
                (let ([state (loop (car x) (car y))])
                  (and state (unify (cdr x) (cdr y) state)))]
              [else (and (equal? x y) state)]))))

  (define (in var domain state)
    (meta-cond [(zero? (optimize-level))
                  (unless (var? var)
                    (assertion-violationf
                      'in
                      "expected (var? var) but got ~s"
                      var))
                  (unless (hash-set? domain)
                    (assertion-violationf
                      'in
                      "expected (hash-set? domain) but got ~s"
                      domain))
                  (hash-set-for-each domain
                    (lambda (element)
                      (unless (and (not (pair? element)) (not (var? element)))
                        (assertion-violationf
                          'in
                          "expected (and (not (pair? element)) (not (var? element))) but got ~s"
                          element))))
                  (unless (state? state)
                    (assertion-violationf
                      'in
                      "expected (state? state) but got ~s"
                      state))])
    (and (positive? (hash-set-size domain))
      (let ([var (walk var state)])
        (if (var? var)
            (cond [(hash-map-lookup (state-domains state) var) =>
                    (lambda (var/domain)
                      (let* ([domain (hash-set-intersect (cdr var/domain) domain)])
                        (and (positive? (hash-set-size domain))
                          (if (= (hash-set-size domain) 1)
                              (make-state `([,var . ,(car (hash-set->list domain))] ,@(state-substitutions state)) (hash-map-delete (state-domains state) var))
                              (make-state (state-substitutions state) (hash-map-insert (state-domains state) `[,var . ,domain]))))))]
                  [(= (hash-set-size domain) 1)
                    (make-state `([,var . ,(car (hash-set->list domain))] ,@(state-substitutions state)) (state-domains state))]
                  [else (make-state (state-substitutions state) (hash-map-insert (state-domains state) `[,var . ,domain]))])
            (and (not (pair? var)) (hash-set-contains? domain var) state))))))
