#!chezscheme

(library (relation)
  (export)

  (import (chezscheme)
          (dbg))

  (export make-var var?)
  (define-record-type var
    [fields name]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(id) (new id)]))])

  (export make-state state? state-substitutions)
  (define-record-type state
    [fields substitutions]
    [protocol (lambda (new)
                (case-lambda
                  [() (new '())]
                  [(substitutions)
                    (meta-cond [(zero? (optimize-level))
                                  (assert (list? substitutions))
                                  (for-each
                                    (lambda (x/y)
                                      (assert (pair? x/y))
                                      (assert (var? (car x/y)))
                                      (assert (not (equal? (car x/y) (cdr x/y)))))
                                    substitutions)])
                    (new substitutions)]))]
    [opaque #t])

  (export extend-substitutions)
  (define (extend-substitutions variable binding state)
    (meta-cond [(zero? (optimize-level))
                  (assert (var? variable))
                  (assert (not (equal? variable binding)))
                  (assert (state? state))])
    (make-state `([,variable . ,binding] ,@(state-substitutions state))))

  (export walk)
  (define (walk e state)
    (meta-cond [(zero? (optimize-level)) (assert (state? state))])
    (let loop ([e e])
      (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
            [(vector? e) (vector-map loop e)]
            [(and (var? e) (assq e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
            [else e])))

  (export unify)
  (define (unify x y state)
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
            [else (and (equal? x y) state)])))

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b #:e?) (eq? a b)))

  (record-writer (record-type-descriptor var)
    (lambda (r textual-output-port wr)
      (cond [(var-name r) => (lambda (name) (put-string textual-output-port "#[var ")
                                            (wr name textual-output-port)
                                            (put-char textual-output-port #\]))]
            [else (put-string textual-output-port "#<var>")]))))
