#!chezscheme

(library (relation)
  (export)

  (import (chezscheme))

  (export make-var var?)
  (define-record-type var
    [fields name]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(id) (new id)]))])

  (export make-state state?)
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
    (assert (state? state))
    (let loop ([e e])
      (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
            [(vector? e) (vector-map loop e)]
            [(and (var? e) (assq e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
            [else e])))

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b #:e?) (eq? a b)))

  (record-writer (record-type-descriptor var)
    (lambda (r textual-output-port wr)
      (cond [(var-name r) => (lambda (name) (put-string textual-output-port "#[var ")
                                            (wr name textual-output-port)
                                            (put-char textual-output-port #\]))]
            [else (put-string textual-output-port "#<var>")]))))
