#!chezscheme

(library (unification)
  (export make-var
          var?
          var-identifier
          make-state
          state?
          unify)

  (import (chezscheme)
          (hash-map)
          (hash-set)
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

  (module (make-state state? state-substitutions state-delayed-goals)
    (define-record-type state
      [fields substitutions delayed-goals]
      [protocol (lambda (new)
                  (case-lambda
                    [() (new (hash-map) '())]
                    [(substitutions delayed-goals)
                      (meta-cond [(zero? (optimize-level))
                                    (assert (hash-map? substitutions))
                                    (hash-map-for-each
                                      substitutions
                                      (lambda (x y)
                                        (assert (var? x))
                                        (assert (not (equal? x y)))))
                                    (assert (list? delayed-goals))
                                    (for-each
                                      (lambda (delayed-goal)
                                        (assert (pair? delayed-goal))
                                        (assert (list? (car delayed-goal)))
                                        (assert (pair? (car delayed-goal)))
                                        (assert (procedure? (cdr delayed-goal)))
                                        (assert (logbit? 1 (procedure-arity-mask (cdr delayed-goal))))
                                        (for-each
                                          (lambda (var) (assert (var? var)))
                                          (car delayed-goal)))
                                      delayed-goals)])
                      (force method-initialization)
                      (new substitutions delayed-goals)]))]
      [opaque #t])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor state)
                      (lambda (a b #:e?) (eq? a b)))))))

  (export extend-delayed-goals)
  (define (extend-delayed-goals variables delayed-goal state)
    (meta-cond [(zero? (optimize-level))
                  (assert (list? variables))
                  (assert (pair? variables))
                  (let loop ([variables variables])
                    (when (pair? variables)
                      (assert (var? (car variables)))
                      (assert (not (member (car variables) (cdr variables))))
                      (loop (cdr variables))))
                  (assert (state? state))
                  (assert (procedure? delayed-goal))
                  (assert (logbit? 1 (procedure-arity-mask delayed-goal)))])
    (let ([variables (walk variables state)])
      (if (for-all var? variables)
          (make-state (state-substitutions state)
                      (cons (cons variables delayed-goal) (state-delayed-goals state)))
          (delayed-goal state))))

  (export extend-substitutions)
  (define (extend-substitutions variable binding state)
    (meta-cond [(zero? (optimize-level))
                  (assert (var? variable))
                  (assert (not (equal? variable binding)))
                  (assert (state? state))
                  (when (var? binding) (assert (not (hash-map-lookup (state-substitutions state) binding))))])
    (if (var? binding)
        (make-state (hash-map-insert (state-substitutions state) (cons variable binding))
                    (subst binding variable (state-delayed-goals state)))
        (let-values ([(vars/goals delayed-goals) (partition (lambda (vars/goal) (memq variable (car vars/goal))) (state-delayed-goals state))])
          (if (null? vars/goals)
              (make-state (hash-map-insert (state-substitutions state) (cons variable binding)) (state-delayed-goals state))
              (do ([vars/goals vars/goals (cdr vars/goals)] [state (make-state (hash-map-insert (state-substitutions state) (cons variable binding)) delayed-goals) ((cdar vars/goals) state)])
                  ((or (not state) (null? vars/goals)) state))))))

  (export walk)
  (define (walk e state)
    (meta-cond [(zero? (optimize-level)) (assert (state? state))])
    (let loop ([e e])
      (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
            [(vector? e) (vector-map loop e)]
            [(and (var? e) (hash-map-lookup (state-substitutions state) e)) => (lambda (x/y) (loop (cdr x/y)))]
            [else e])))

  (define (unify x y state)
    (and state
      (begin
        (meta-cond [(zero? (optimize-level)) (assert (state? state))])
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
                [else (and (equal? x y) state)]))))))
