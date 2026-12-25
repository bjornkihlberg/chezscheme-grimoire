#!chezscheme

(library (static-analysis type-checker simple)
  (export initial-state
          state?

          Complex
          Exact-Complex
          Inexact-Complex
          Rational-Complex
          Real
          Positive-Real
          Negative-Real
          Nonpositive-Real
          Nonnegative-Real
          Rational
          Positive-Rational
          Negative-Rational
          Nonpositive-Rational
          Nonnegative-Rational
          Int
          Positive-Int
          Negative-Int
          Nonpositive-Int
          Nonnegative-Int
          Float
          Positive-Float
          Negative-Float
          Nonpositive-Float
          Nonnegative-Float

          Symbol
          String
          Char
          Bool
          FxVector
          FlVector
          ByteVector

          :>

          type?
          literal-type?

          make-meta-type
          make-data-type
          make-function-type
          make-universal-type
          make-skolem-type
          make-union-type
          make-refined-type)

  (import (chezscheme)
          (immutable-record)
          (hash-map)
          (hash-set)
          (only (utilities) ~~> ~> option)
          (dbg))

  (define (literal-type? obj)
    (or (symbol? obj)
        (number? obj)
        (string? obj)
        (char? obj)
        (boolean? obj)
        (fxvector? obj)
        (flvector? obj)
        (bytevector? obj)
        (null? obj)
        (eof-object? obj)))

  (define (type? obj)
    (or (meta-type? obj)
        (data-type? obj)
        (function-type? obj)
        (universal-type? obj)
        (skolem-type? obj)
        (union-type? obj)
        (number-type? obj)
        (literal-type? obj)
        (refined-type? obj)))

  (define-immutable-record (meta-type id)
    (lambda (new) (lambda () (new (gensym "t")))))

  (define-immutable-record (state substitutions)
    (lambda (new)
      (lambda (substitutions)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? substitutions))
                      (for-each
                        (lambda (binding)
                          (assert (pair? binding))
                          (assert (meta-type? (car binding)))
                          (assert (type? (cdr binding))))
                        substitutions)])
        (new substitutions))))

  (define-immutable-record (data-type id contravariants covariants)
    (lambda (new)
      (rec make-data-type
        (case-lambda
          [(id) (make-data-type id '#() '#())]
          [(id covariants) (make-data-type id '#() covariants)]
          [(id contravariants covariants)
            (meta-cond [(fx= (debug-level) 3)
                          (assert (symbol? id))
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
    (lambda (new) (lambda () (new (gensym "t")))))

  (define-immutable-record (union-type alternatives)
    (lambda (new)
      (lambda alternatives
        (meta-cond [(fx= (debug-level) 3) (for-each (~~> (assert (type? <>))) alternatives)])
        (new alternatives))))

  (define-immutable-record (refined-type type refinements)
    (lambda (new)
      (lambda (type . refinements)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (type? type))
                      (for-each
                        (lambda (refinements)
                          (assert (pair? refinements))
                          (assert (symbol? (car refinements))))
                        refinements)])
        (new type refinements))))

  (define-immutable-record (number-type complex rational negative zero positive exact inexact)
    (lambda (new)
      (lambda (complex rational negative zero positive exact inexact)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (boolean? complex))
                      (assert (boolean? rational))
                      (assert (boolean? negative))
                      (assert (boolean? zero))
                      (assert (boolean? positive))
                      (when complex
                        (assert negative)
                        (assert zero)
                        (assert positive))
                      (assert (or negative zero positive))
                      (assert (boolean? exact))
                      (assert (boolean? inexact))
                      (assert (or exact inexact))
                      (when rational
                        (assert exact)
                        (assert (not inexact)))])
        (new complex rational negative zero positive exact inexact))))

  (define (number-type:> t0 t1)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (number-type? t0))
                  (assert (type? t1))
                  (assert (not (meta-type? t1)))])
    (if (number-type? t1)
        (and  (or (number-type-complex  t0) (not (number-type-complex  t1)))
              (or (number-type-rational t0) (not (number-type-rational t1)))
              (or (number-type-negative t0) (not (number-type-negative t1)))
              (or (number-type-zero     t0) (not (number-type-zero     t1)))
              (or (number-type-positive t0) (not (number-type-positive t1)))
              (or (number-type-exact    t0) (not (number-type-exact    t1)))
              (or (number-type-inexact  t0) (not (number-type-inexact  t1))))
        (and  (number? t1)
              (or (number-type-complex  t0) (real? t1))
              (or (number-type-rational t0) (if (complex? t1)
                                                (and (not (ratnum? (real-part t1))) (not (ratnum? (imag-part t1))))'
                                                (not (ratnum? t1))))
              (or (number-type-negative t0) (not (negative? t1)))
              (or (number-type-zero     t0) (not (zero?     t1)))
              (or (number-type-positive t0) (not (positive? t1)))
              (or (number-type-exact    t0) (not (exact?    t1)))
              (or (number-type-inexact  t0) (not (inexact?  t1))))))

  (define initial-state (make-state '()))

  (define Complex                  (make-number-type #t #f #t #t #t #t #t))
  (define Exact-Complex            (make-number-type #t #f #t #t #t #t #f))
  (define Inexact-Complex          (make-number-type #t #f #t #t #t #f #t))
  (define Rational-Complex         (make-number-type #t #t #t #t #t #t #f))

  (define Real                     (make-number-type #f #f #t #t #t #t #t))
  (define Positive-Real            (make-number-type #f #f #f #f #t #t #t))
  (define Negative-Real            (make-number-type #f #f #t #f #f #t #t))
  (define Nonpositive-Real         (make-number-type #f #f #t #t #f #t #t))
  (define Nonnegative-Real         (make-number-type #f #f #f #t #t #t #t))

  (define Rational                 (make-number-type #f #t #t #t #t #t #f))
  (define Positive-Rational        (make-number-type #f #t #f #f #t #t #f))
  (define Negative-Rational        (make-number-type #f #t #t #f #f #t #f))
  (define Nonpositive-Rational     (make-number-type #f #t #t #t #f #t #f))
  (define Nonnegative-Rational     (make-number-type #f #t #f #t #t #t #f))

  (define Int                      (make-number-type #f #f #t #t #t #t #f))
  (define Positive-Int             (make-number-type #f #f #f #f #t #t #f))
  (define Negative-Int             (make-number-type #f #f #t #f #f #t #f))
  (define Nonpositive-Int          (make-number-type #f #f #t #t #f #t #f))
  (define Nonnegative-Int          (make-number-type #f #f #f #t #t #t #f))

  (define Float                    (make-number-type #f #f #t #t #t #f #t))
  (define Positive-Float           (make-number-type #f #f #f #f #t #f #t))
  (define Negative-Float           (make-number-type #f #f #t #f #f #f #t))
  (define Nonpositive-Float        (make-number-type #f #f #t #t #f #f #t))
  (define Nonnegative-Float        (make-number-type #f #f #f #t #t #f #t))

  (define Symbol-id '#:Symbol)
  (define Symbol (make-data-type Symbol-id))
  (define String-id '#:String)
  (define String (make-data-type String-id))
  (define Char-id '#:Char)
  (define Char (make-data-type Char-id))
  (define Bool-id '#:Bool)
  (define Bool (make-data-type Bool-id))

  (define FxVector-id '#:FxVector)
  (define FxVector
    (case-lambda
      [() (make-data-type FxVector-id (vector Nonnegative-Int))]
      [(n)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (fixnum? n))
                      (assert (fxnonnegative? n))])
        (make-data-type FxVector-id (vector n))]))

  (define FlVector-id '#:FlVector)
  (define FlVector
    (case-lambda
      [() (make-data-type FlVector-id (vector Nonnegative-Int))]
      [(n)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (fixnum? n))
                      (assert (fxnonnegative? n))])
        (make-data-type FlVector-id (vector n))]))

  (define ByteVector-id '#:ByteVector)
  (define ByteVector
    (case-lambda
      [() (make-data-type ByteVector-id (vector Nonnegative-Int))]
      [(n)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (fixnum? n))
                      (assert (fxnonnegative? n))])
        (make-data-type ByteVector-id (vector n))]))

  (define (lookup t state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (meta-type? t))
                  (assert (state? state))])
    (let loop ([t t])
      (cond [(and (meta-type? t) (assoc t (state-substitutions state))) => (~~> (loop (cdr <>)))]
            [else t])))

  (define :>
    (case-lambda
      [(t0 t1) (:> t0 t1 initial-state)]
      [(t0 t1 state)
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
                          (make-state `([,t0 . ,t1] ,@(state-substitutions state))))
                      (:> t0 t1 state)))]
              [(meta-type? t0)
                (let ([t0 (lookup t0 state)])
                  (if (meta-type? t0)
                      (make-state `([,t0 . ,t1] ,@(state-substitutions state)))
                      (:> t0 t1 state)))]
              [(meta-type? t1)
                (let ([t1 (lookup t1 state)])
                  (if (meta-type? t1)
                      (make-state `([,t1 . ,t0] ,@(state-substitutions state)))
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
              [(refined-type? t0)
                (if (null? (refined-type-refinements t0))
                    (:> (refined-type-type t0) t1 state)
                    (and (refined-type? t1) (pair? (refined-type-refinements t1))
                      (option ?
                        (~> (fold-left
                              (lambda (state t0-refinement)
                                (? (exists
                                    (lambda (t1-refinement)
                                      (and (symbol=? (car t0-refinement) (car t1-refinement))
                                        (= (length t0-refinement) (length t1-refinement))
                                        (option ?
                                          (fold-left
                                            (lambda (state t0 t1) (? (:> t0 t1 state)))
                                            state
                                            t0-refinement
                                            t1-refinement))))
                                    (refined-type-refinements t1))))
                              state
                              (refined-type-refinements t0))
                            (:> (refined-type-type t0) (refined-type-type t1) <>)))))]
              [(refined-type? t1) (:> t0 (refined-type-type t1) state)]
              [(union-type? t1)
                (option ?
                  (fold-left
                    (lambda (state t1) (? (:> t0 t1 state)))
                    state
                    (union-type-alternatives t1)))]
              [(union-type? t0) (exists (~~> (:> <> t1 state)) (union-type-alternatives t0))]
              [(literal-type? t0) (and (equal? t0 t1) state)]
              [(number-type? t0) (and (number-type:> t0 t1) state)]
              [(number-type? t1) #f]
              [(or (null? t1) (eof-object? t1)) #f]
              [(skolem-type? t0) (and (skolem-type? t1) (symbol=? (skolem-type-id t0) (skolem-type-id t1)) state)]
              [(symbol? t1) (and (data-type? t0) (eq? (data-type-id t0) Symbol-id) state)]
              [(string? t1) (and (data-type? t0) (eq? (data-type-id t0) String-id) state)]
              [(char? t1) (and (data-type? t0) (eq? (data-type-id t0) Char-id) state)]
              [(boolean? t1) (and (data-type? t0) (eq? (data-type-id t0) Bool-id) state)]
              [(fxvector? t1)
                (and (data-type? t0) (eq? (data-type-id t0) FxVector-id)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (fxvector-length t1) state)))]
              [(flvector? t1)
                (and (data-type? t0) (eq? (data-type-id t0) FlVector-id)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (flvector-length t1) state)))]
              [(bytevector? t1)
                (and (data-type? t0) (eq? (data-type-id t0) ByteVector-id)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (bytevector-length t1) state)))]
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
              [else (meta-cond [(fx= (debug-level) 3) (assert (function-type? t0))])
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
                            (vector->list (function-type-parameter-types t1)))))])])))
