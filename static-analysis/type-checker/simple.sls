#!chezscheme

(library (static-analysis type-checker simple)
  (export initial-state
          state?

          :>

          type?
          make-meta-type
          make-data-type
          make-function-type
          make-universal-type
          make-skolem-type)

  (import (chezscheme)
          (immutable-record)
          (only (utilities) ~~> ~> option)
          (dbg))

  (define (type? obj)
    (or (meta-type? obj)
        (data-type? obj)
        (function-type? obj)
        (universal-type? obj)
        (skolem-type? obj)))

  (define-immutable-record (meta-type id)
    (lambda (new)
      (case-lambda
        [() (new (gensym "t"))]
        [(id)
          (meta-cond [(fx= (debug-level) 3) (assert (symbol? id))])
          (new id)])))

  (define-immutable-record (state bindings proofs disproofs)
    (lambda (new)
      (lambda (bindings proofs disproofs)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? bindings))
                      (for-each (~~> (begin (assert (pair? <>))
                                            (assert (meta-type? (car <>)))
                                            (assert (or (meta-type? (cdr <>)) (type? (cdr <>))))))
                                bindings)
                      (assert (list? proofs))
                      (for-each (~~> (begin (assert (pair? <>))
                                            (assert (symbol? (car <>)))
                                            (assert (pair? (cdr <>)))
                                            (assert (list? (cdr <>)))))
                                proofs)
                      (assert (list? disproofs))
                      (for-each (~~> (begin (assert (pair? <>))
                                            (assert (symbol? (car <>)))
                                            (assert (pair? (cdr <>)))
                                            (assert (list? (cdr <>)))))
                                disproofs)])
        (new bindings proofs disproofs))))

  (define-immutable-record (data-type id contravariants covariants)
    (lambda (new)
      (rec make-data-type
        (case-lambda
          [(id) (make-data-type id '#() '#())]
          [(id covariants) (make-data-type id '#() covariants)]
          [(id contravariants covariants)
            (meta-cond [(fx= (debug-level) 3)
                          (unless (symbol? id)
                            (assert (list? id))
                            (assert (pair? id))
                            (assert (symbol? (car id)))
                            (for-each (~~> (unless (symbol? <>) (assert (fixnum? <>)) (assert (fxnonnegative? <>)))) (cdr id)))
                          (assert (vector? contravariants))
                          (vector-for-each (~~> (assert (type? <>))) contravariants)
                          (assert (vector? covariants))
                          (vector-for-each (~~> (assert (type? <>))) covariants)])
            (new id contravariants covariants)]))))

  (define-immutable-record (function-type parameter-types return-type)
    (lambda (new)
      (lambda (parameter-types return-type)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (vector? parameter-types))
                      (vector-for-each (~~> (assert (type? <>))) parameter-types)
                      (assert (type? return-type))])
        (new parameter-types return-type))))

  (define-immutable-record (universal-type procedure)
    (lambda (new)
      (lambda (procedure)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (procedure? procedure))
                      (assert (= (bitwise-bit-count (procedure-arity-mask procedure)) 1))
                      (let ([arity (bitwise-first-bit-set (procedure-arity-mask procedure))])
                        (assert (> arity 0))
                        (assert (type? (apply procedure (map (~~> (make-skolem-type)) (iota arity))))))])
        (new procedure))))

  (define-immutable-record (skolem-type id)
    (lambda (new)
      (case-lambda
        [() (new (gensym "t"))]
        [(id)
          (meta-cond [(fx= (debug-level) 3) (assert (symbol? id))])
          (new id)])))

  (define initial-state (make-state '() '() '()))

  (define (lookup t state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (meta-type? t))
                  (assert (state? state))])
    (let loop ([t t])
      (cond [(and (meta-type? t) (assoc t (state-bindings state))) => (~~> (loop (cdr <>)))]
            [else t])))

  (define (:> t0 t1 state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t0))
                  (assert (type? t1))
                  (assert (state? state))])
    (cond [(and (meta-type? t0) (meta-type? t1))
            (let ([t0 (lookup t0 state)]
                  [t1 (lookup t1 state)])
              (if (and (meta-type? t0) (meta-type? t1))
                  (if (equal? t0 t1)
                      state
                      (make-state `([,t0 . ,t1] ,@(state-bindings state))
                                  (state-proofs state)
                                  (state-disproofs state)))
                  (:> t0 t1 state)))]
          [(meta-type? t0)
            (let ([t0 (lookup t0 state)])
              (if (meta-type? t0)
                  (make-state `([,t0 . ,t1] ,@(state-bindings state))
                              (state-proofs state)
                              (state-disproofs state))
                  (:> t0 t1 state)))]
          [(meta-type? t1)
            (let ([t1 (lookup t1 state)])
              (if (meta-type? t1)
                  (make-state `([,t1 . ,t0] ,@(state-bindings state))
                              (state-proofs state)
                              (state-disproofs state))
                  (:> t0 t1 state)))]
          [(universal-type? t0)
            (let* ([f (universal-type-procedure t0)] [arity (bitwise-first-bit-set (procedure-arity-mask f))])
              (:> (apply f (map (~~> (make-skolem-type)) (iota arity)))
                  t1
                  state))]
          [(universal-type? t1)
            (let* ([f (universal-type-procedure t1)] [arity (bitwise-first-bit-set (procedure-arity-mask f))])
              (:> t0
                  (apply f (map (~~> (make-meta-type)) (iota arity)))
                  state))]
          [(skolem-type? t0) (and (skolem-type? t1) (symbol=? (skolem-type-id t0) (skolem-type-id t1)) state)]
          [(data-type? t0)
            (option ?
              (? (data-type? t1))
              (? (equal? (data-type-id t0) (data-type-id t1)))
              (? (= (vector-length (data-type-covariants t0))
                    (vector-length (data-type-covariants t1))))
              (? (= (vector-length (data-type-contravariants t0))
                    (vector-length (data-type-contravariants t1))))
              (~> state
                  (fold-left
                    (lambda (state t0 t1) (? (:> t0 t1 state)))
                    <>
                    (vector->list (data-type-covariants t0))
                    (vector->list (data-type-covariants t1)))
                  (fold-left
                    (lambda (state t1 t0) (? (:> t0 t1 state)))
                    <>
                    (vector->list (data-type-contravariants t0))
                    (vector->list (data-type-contravariants t1)))))]
          [(function-type? t0)
            (option ?
              (? (function-type? t1))
              (? (= (vector-length (function-type-parameter-types t0))
                    (vector-length (function-type-parameter-types t1))))
              (~> state
                  (? (:> (function-type-return-type t0) (function-type-return-type t1) <>))
                  (fold-left
                    (lambda (state t0 t1) (? (:> t1 t0 state)))
                    <>
                    (vector->list (function-type-parameter-types t0))
                    (vector->list (function-type-parameter-types t1)))))]
          [else (assert-unreachable)])))
