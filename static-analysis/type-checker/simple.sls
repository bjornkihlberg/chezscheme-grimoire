#!chezscheme

(library (static-analysis type-checker simple)
  (export initial-state
          state?

          meta-types-counter
          lookup-type

          Any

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
          Vector

          Symbol?
          String?
          Char?
          Bool?
          Vector?
          FxVector?
          FlVector?
          ByteVector?

          :>

          type?
          literal-type?
          row?
          row-field?
          number-type?

          make-data-type
          data-type?
          data-type-id
          data-type-covariants
          data-type-contravariants

          make-meta-type
          meta-type?
          meta-type-id
          make-skolem-type
          skolem-type?
          skolem-type-id
          make-meta-row
          meta-row?
          meta-row-id
          make-skolem-row
          skolem-row?
          skolem-row-id
          make-type-row
          type-row?
          type-row-types
          type-row-rest
          make-mu-type
          mu-type?
          mu-type-shell
          make-function-type
          function-type?
          function-type-parameter-types
          function-type-return-type
          make-universal-type
          universal-type?
          universal-type-kinds
          universal-type-procedure
          universal-type/metas
          universal-type/skolems
          make-union-type
          union-type?
          union-type-alternatives
          make-refined-type
          refined-type?
          refined-type-type
          refined-type-refinements)

  (import (chezscheme)
          (immutable-record)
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
    (or (eq? obj Any)
        (meta-type? obj)
        (data-type? obj)
        (mu-type? obj)
        (function-type? obj)
        (universal-type? obj)
        (skolem-type? obj)
        (union-type? obj)
        (number-type? obj)
        (literal-type? obj)
        (refined-type? obj)
        (and (vector? obj)
          (do ([i (fx1- (vector-length obj)) (fx1- i)])
              ((not (and (fxnonnegative? i) (type? (vector-ref obj i))))
                (fxnegative? i))))))

  (define-immutable-record (any-type))

  (define Any (make-any-type))

  (define meta-types-counter (make-parameter 0))

  (define-immutable-record (meta-type id)
    (lambda (new)
      (lambda ()
        (let ([i (meta-types-counter)])
          (meta-types-counter (fx1+ i))
          (new (gensym (format #f "mt-~s" i)))))))

  (define-immutable-record (skolem-type id)
    (lambda (new)
      (lambda ()
        (let ([i (meta-types-counter)])
          (meta-types-counter (fx1+ i))
          (new (gensym (format #f "st-~s" i)))))))

  (define-immutable-record (meta-row id)
    (lambda (new)
      (lambda ()
        (let ([i (meta-types-counter)])
          (meta-types-counter (fx1+ i))
          (new (gensym (format #f "mr-~s" i)))))))

  (define-immutable-record (skolem-row id)
    (lambda (new)
      (lambda ()
        (let ([i (meta-types-counter)])
          (meta-types-counter (fx1+ i))
          (new (gensym (format #f "sr-~s" i)))))))

  (define (row-field? obj)
    (cond [(vector? obj) (for-all row-field? (vector->list obj))]
          [(pair? obj) (and (row-field? (car obj)) (row-field? (cdr obj)))]
          [else (or (symbol? obj)
                    (string? obj)
                    (fixnum? obj)
                    (boolean? obj)
                    (char? obj)
                    (null? obj)
                    (eof-object? obj)
                    (fxvector? obj)
                    (flvector? obj)
                    (bytevector? obj))]))

  (define-immutable-record (state substitutions row-bindings)
    (lambda (new)
      (lambda (substitutions row-bindings)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? substitutions))
                      (for-each
                        (lambda (substitution)
                          (assert (pair? substitution))
                          (assert (meta-type? (car substitution)))
                          (assert (type? (cdr substitution))))
                        substitutions)
                      (assert (list? row-bindings))
                      (for-each
                        (lambda (row-binding)
                          (assert (pair? row-binding))
                          (assert (meta-row? (car row-binding)))
                          (assert (row? (cdr row-binding))))
                        row-bindings)])
        (new substitutions row-bindings))))

  (define-immutable-record (type-row types rest)
    (lambda (new)
      (lambda (types rest)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? types))
                      (for-each
                        (lambda (row)
                          (assert (pair? row))
                          (assert (row-field? (car row)))
                          (assert (type? (cdr row))))
                        types)
                      (let loop ([types types])
                        (unless (null? types)
                          (assert (not (assoc (caar types) (cdr types))))
                          (loop (cdr types))))
                      (when rest (assert (or (meta-row? rest) (skolem-row? rest))))])
        (new types rest)))
    (lambda (self textual-output-port wr)
      (put-string textual-output-port "#<type-row")
      (unless (null? (type-row-types self))
        (for-each
          (lambda (k/t)
            (put-char textual-output-port #\space)
            (put-char textual-output-port #\{)
            (wr (car k/t) textual-output-port)
            (put-string textual-output-port ": ")
            (wr (cdr k/t) textual-output-port)
            (put-char textual-output-port #\}))
          (type-row-types self)))
      (when (type-row-rest self)
        (put-string textual-output-port " | ")
        (if (skolem-row? (type-row-rest self))
            (wr (skolem-row-id (type-row-rest self)) textual-output-port)
            (wr (meta-row-id (type-row-rest self)) textual-output-port)))
      (put-char textual-output-port #\>)))

  (define (row? obj)
    (or (meta-row? obj)
        (type-row? obj)
        (skolem-row? obj)))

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
                          (vector-for-each (~~> (assert (or (type? <>) (row? <>)))) contravariants)
                          (assert (vector? covariants))
                          (vector-for-each (~~> (assert (or (type? <>) (row? <>)))) covariants)])
            (new id contravariants covariants)]))))

  (define-immutable-record (mu-type shell peel)
    (lambda (new)
      (lambda (shell peel)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (data-type? shell))
                      (assert (procedure? peel))
                      (assert (logbit? 0 (procedure-arity-mask peel)))])
        (new shell peel))))

  (define-immutable-record (function-type parameter-types return-type)
    (lambda (new)
      (lambda (parameter-types return-type)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (vector? parameter-types))
                      (vector-for-each (~~> (assert (type? <>))) parameter-types)
                      (assert (type? return-type))])
        (new parameter-types return-type))))

  (define-immutable-record (universal-type kinds procedure)
    (lambda (new)
      (lambda (kinds procedure)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? kinds))
                      (for-each
                        (~~> (assert (memq <> '(type row))))
                        kinds)
                      (assert (procedure? procedure))
                      (assert (= (bitwise-bit-count (procedure-arity-mask procedure)) 1))
                      (let ([arity (bitwise-first-bit-set (procedure-arity-mask procedure))])
                        (assert (> arity 0))
                        (assert (= (length kinds) arity))
                        (assert (type? (apply procedure (map (~~> (case <>
                                                                    [type (make-skolem-type)]
                                                                    [else (assert (symbol=? <> 'row))
                                                                          (make-skolem-row)]))
                                                        kinds)))))])
        (new kinds procedure))))

  (define (universal-type/metas type)
    (meta-cond [(fx= (debug-level) 3) (assert (universal-type? type))])
    (apply  (universal-type-procedure type)
            (map  (~~>  (if (eq? <> 'type)
                            (make-meta-type)
                            (begin
                              (meta-cond [(fx= (debug-level) 3) (assert (symbol=? <> 'row))])
                              (make-meta-row))))
                  (universal-type-kinds type))))

  (define (universal-type/skolems type)
    (meta-cond [(fx= (debug-level) 3) (assert (universal-type? type))])
    (apply  (universal-type-procedure type)
            (map  (~~>  (if (eq? <> 'type)
                            (make-skolem-type)
                            (begin
                              (meta-cond [(fx= (debug-level) 3) (assert (symbol=? <> 'row))])
                              (make-skolem-row))))
                  (universal-type-kinds type))))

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
                        (lambda (refinement)
                          (assert (pair? refinement))
                          (assert (symbol? (car refinement))))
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

  (define initial-state (make-state '() '()))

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

  (define Vector-id '#:Vector)
  (define Vector
    (case-lambda
      [(t)
        (meta-cond [(fx= (debug-level) 3) (assert (type? t))])
        (make-data-type Vector-id (vector Nonnegative-Int t))]
      [(n t)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (fixnum? n))
                      (assert (fxnonnegative? n))])
        (make-data-type Vector-id (vector n t))]))

  (define (Symbol? obj) (and (data-type? obj) (symbol=? (data-type-id obj) Symbol-id)))
  (define (String? obj) (and (data-type? obj) (symbol=? (data-type-id obj) String-id)))
  (define (Char? obj) (and (data-type? obj) (symbol=? (data-type-id obj) Char-id)))
  (define (Bool? obj) (and (data-type? obj) (symbol=? (data-type-id obj) Bool-id)))

  (define (Vector? obj) (and (data-type? obj) (symbol=? (data-type-id obj) Vector-id)))
  (define (FxVector? obj) (and (data-type? obj) (symbol=? (data-type-id obj) FxVector-id)))
  (define (FlVector? obj) (and (data-type? obj) (symbol=? (data-type-id obj) FlVector-id)))
  (define (ByteVector? obj) (and (data-type? obj) (symbol=? (data-type-id obj) ByteVector-id)))

  (define (lookup-type t state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t))
                  (assert (state? state))])
    (let loop ([t t])
      (cond [(and (meta-type? t) (assoc t (state-substitutions state))) => (~~> (loop (cdr <>)))]
            [(data-type? t)
              (make-data-type
                (data-type-id t)
                (vector-map loop (data-type-contravariants t))
                (vector-map loop (data-type-covariants t)))]
            [(function-type? t)
              (make-function-type
                (vector-map loop (function-type-parameter-types t))
                (loop (function-type-return-type t)))]
            [else t])))

  (define (lookup-row r state on-failure)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (row? r))
                  (assert (state? state))
                  (assert (procedure? on-failure))
                  (assert (logbit? 0 (procedure-arity-mask on-failure)))])
    (let loop ([r r])
      (cond [(and (meta-row? r) (assoc r (state-row-bindings state))) => (~~> (loop (cdr <>)))]
            [(type-row? r)
              (let ([rest (loop (type-row-rest r))])
                (if (eq? rest (type-row-rest r))
                    r
                    (if (type-row? rest)
                        (let ([rs-0 (type-row-types r)]
                              [rs-1 (type-row-types rest)])
                          (if (exists (~~> (assoc (car <>) rs-1)) rs-0)
                              (on-failure)
                              (make-type-row (append rs-0 rs-1) (type-row-rest rest))))
                        (unsafe-make-type-row (type-row-types r) rest))))]
            [else r])))

  (define row>=
    (case-lambda
      [(r0 r1) (row>= r0 r1 initial-state)]
      [(r0 r1 state)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (row? r0))
                      (assert (row? r1))
                      (assert (state? state))])
        (call/1cc
          (lambda (k)
            (let ([on-failure (lambda () (k #f))])
              (let loop ([r0 (lookup-row r0 state on-failure)] [r1 (lookup-row r1 state on-failure)])
                (meta-cond [(fx= (debug-level) 3)
                              (when r0 (assert (row? r0)))
                              (when r1 (assert (row? r1)))])
                (cond [(equal? r0 r1) state]
                      [(meta-row? r0)
                        (make-state (state-substitutions state)
                                    `([,r0 . ,(if r1 r1 (make-type-row '() #f))] ,@(state-row-bindings state)))]
                      [(meta-row? r1) (loop r1 r0)]
                      [(and (type-row? r0) (null? (type-row-types r0))) (loop (type-row-rest r0) r1)]
                      [(and (type-row? r1) (null? (type-row-types r1))) (loop r0 (type-row-rest r1))]
                      [(and (type-row? r0) (type-row? r1))
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (pair? (type-row-types r0)))
                                      (assert (pair? (type-row-types r1)))])
                        (let*-values ([(r0-a r0-b) (partition (~~> (assoc (car <>) (type-row-types r1))) (type-row-types r0))]
                                      [(r1-a r1-b) (partition (~~> (assoc (car <>) r0-a)) (type-row-types r1))])
                          (~> (fold-left
                                (lambda (state k/t0)
                                  (let ([k/t1 (assoc (car k/t0) r1-a)])
                                    (meta-cond [(fx= (debug-level) 3)
                                                  (assert (pair? k/t0))
                                                  (assert (pair? k/t1))
                                                  (assert (type? (cdr k/t0)))
                                                  (assert (type? (cdr k/t1)))])
                                    (or (:> (cdr k/t0) (cdr k/t1) state) (k #f))))
                                state
                                r0-a)
                              (if (and (pair? r0-b) (pair? r1-b))
                                  (and (meta-row? (type-row-rest r0)) (meta-row? (type-row-rest r1))
                                    (not (equal? (type-row-rest r0) (type-row-rest r1)))
                                    (let ([x (make-meta-row)])
                                      (~> (row>= (type-row-rest r0) (make-type-row r1-b x) <>)
                                          (row>= (type-row-rest r1) (make-type-row r0-b x) <>))))
                                  (row>=
                                    (make-type-row r0-b (type-row-rest r0))
                                    (make-type-row r1-b (type-row-rest r1))
                                    <>))))]
                      [else #f])))))]))

  (define :>
    (case-lambda
      [(t0 t1) (:> t0 t1 initial-state)]
      [(t0 t1 state)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (type? t0))
                      (assert (type? t1))
                      (assert (state? state))])
        (cond [(and (meta-type? t0) (meta-type? t1))
                (let ([t0 (lookup-type t0 state)]
                      [t1 (lookup-type t1 state)])
                  (if (and (meta-type? t0) (meta-type? t1))
                      (if (equal? t0 t1)
                          state
                          (make-state `([,t0 . ,t1] ,@(state-substitutions state))
                                      (state-row-bindings state)))
                      (:> t0 t1 state)))]
              [(meta-type? t0)
                (let ([t0 (lookup-type t0 state)])
                  (if (meta-type? t0)
                      (make-state `([,t0 . ,t1] ,@(state-substitutions state))
                                  (state-row-bindings state))
                      (:> t0 t1 state)))]
              [(meta-type? t1)
                (let ([t1 (lookup-type t1 state)])
                  (if (meta-type? t1)
                      (make-state `([,t1 . ,t0] ,@(state-substitutions state))
                                  (state-row-bindings state))
                      (:> t0 t1 state)))]
              [(eq? t0 Any) state]
              [(eq? t1 Any) #f]
              [(universal-type? t0) (:> (universal-type/skolems t0) t1 state)]
              [(universal-type? t1) (:> t0 (universal-type/metas t1) state)]
              [(and (refined-type? t0) (null? (refined-type-refinements t0))) (:> (refined-type-type t0) t1 state)]
              [(and (refined-type? t1) (null? (refined-type-refinements t1))) (:> t0 (refined-type-type t1) state)]
              [(refined-type? t0)
                (and (refined-type? t1)
                  (for-all
                    (~~> (member <> (refined-type-refinements t1)))
                    (refined-type-refinements t0))
                  (:> (refined-type-type t0) (refined-type-type t1) state))]
              [(refined-type? t1) (:> t0 (refined-type-type t1) state)]
              [(union-type? t1)
                (option ?
                  (fold-left
                    (lambda (state t1) (? (:> t0 t1 state)))
                    state
                    (union-type-alternatives t1)))]
              [(union-type? t0) (exists (~~> (:> <> t1 state)) (union-type-alternatives t0))]
              [(and (mu-type? t0) (mu-type? t1)) (:> (mu-type-shell t0) (mu-type-shell t1) state)]
              [(mu-type? t0) (:> (force (mu-type-peel t0)) t1 state)]
              [(mu-type? t1) (:> t0 (force (mu-type-peel t1)) state)]
              [(literal-type? t0) (and (equal? t0 t1) state)]
              [(number-type? t0) (and (number-type:> t0 t1) state)]
              [(number-type? t1) #f]
              [(or (null? t1) (eof-object? t1)) #f]
              [(skolem-type? t0) (and (skolem-type? t1) (symbol=? (skolem-type-id t0) (skolem-type-id t1)) state)]
              [(symbol? t1) (and (Symbol? t0) state)]
              [(string? t1) (and (String? t0) state)]
              [(char? t1) (and (Char? t0) state)]
              [(boolean? t1) (and (Bool? t0) state)]
              [(fxvector? t1)
                (and (FxVector? t0)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (fxvector-length t1) state)))]
              [(flvector? t1)
                (and (FlVector? t0)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (flvector-length t1) state)))]
              [(bytevector? t1)
                (and (ByteVector? t0)
                  (begin
                    (meta-cond [(fx= (debug-level) 3) (assert (= (vector-length (data-type-covariants t0)) 1))])
                    (:> (vector-ref (data-type-covariants t0) 0) (bytevector-length t1) state)))]
              [(vector? t0)
                (if (vector? t1)
                    (and (= (vector-length t0) (vector-length t1))
                      (option ?
                        (fold-left
                          (lambda (state t0 t1) (? (:> t0 t1 state)))
                          state
                          (vector->list t0)
                          (vector->list t1))))
                    (and (Vector? t1)
                      (number? (vector-ref (data-type-covariants t1) 0))
                      (= (vector-length t0) (vector-ref (data-type-covariants t1) 0))
                      (option ?
                        (fold-left
                          (lambda (state t0) (? (:> t0 (vector-ref (data-type-covariants t1) 1) state)))
                          state
                          (vector->list t0)))))]
              [(vector? t1)
                (and (Vector? t0)
                  (if (number? (vector-ref (data-type-covariants t0) 0))
                      (= (vector-length t1) (vector-ref (data-type-covariants t0) 0))
                      (option ?
                        (fold-left
                          (lambda (state t1) (? (:> (vector-ref (data-type-covariants t0) 1) t1 state)))
                          state
                          (vector->list t1))))
                  (option ?
                    (fold-left
                      (lambda (state t1) (? (:> (vector-ref (data-type-covariants t0) 1) t1 state)))
                      state
                      (vector->list t1))))]
              [(data-type? t0)
                (option ?
                  (? (data-type? t1))
                  (? (symbol=? (data-type-id t0) (data-type-id t1)))
                  (? (= (vector-length (data-type-covariants t0))
                        (vector-length (data-type-covariants t1))))
                  (? (= (vector-length (data-type-contravariants t0))
                        (vector-length (data-type-contravariants t1))))
                  (~> state
                      (fold-left
                        (lambda (state t0 t1)
                          (?  (if (and (type? t0) (type? t1))
                                  (:> t0 t1 state)
                                  (and (row? t0) (row? t1)
                                    (row>= t0 t1 state)))))
                        <>
                        (vector->list (data-type-covariants t0))
                        (vector->list (data-type-covariants t1)))
                      (fold-left
                        (lambda (state t0 t1)
                          (?  (if (and (type? t0) (type? t1))
                                  (:> t1 t0 state)
                                  (and (row? t0) (row? t1)
                                    (row>= t1 t0 state)))))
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
