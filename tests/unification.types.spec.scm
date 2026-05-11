#!chezscheme

(import (chezscheme)
        (unification types)
        (prefix (unification core) core:)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(random-seed 1234567)

(define (gen:program instructions)
  (let ([gen:instructions (apply gen:shuffle instructions)])
    (lambda ()
      (fold-left
        (lambda (program instruction) (lambda (state) (instruction (program state))))
        (lambda (state) state)
        (force gen:instructions)))))

(define-record-type my-type
  [parent core:type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define test-type (make-my-type))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'default-type-predicate))
            (assert (equal? (condition-message e) "unknown type ~s"))
            (assert (equal? (condition-irritants e) (list test-type)))]
          [else (raise e)])
  (default-type-predicate test-type 55 core:initial-state)
  (assert #f))

(define gen:symbol-not-gensym
  (apply gen:elem-of
    '(a0 b0 c0 d0 e0 f0 g0 h0 i0 j0 k0 l0 m0 n0 o0
      a1 b1 c1 d1 e1 f1 g1 h1 i1 j1 k1 l1 m1 n1 o1)))

(define gen:symbol-gensym (apply gen:elem-of (map (~~> (gensym "sym")) (iota 20))))

(define gen:symbol (gen:one-of gen:symbol-not-gensym gen:symbol-gensym))

(define gen:atomic-value
  (gen:one-of
    (lambda () '())
    gen:boolean
    gen:symbol
    gen:char
    (gen:string 5)
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(define gen:type>
  (gen:one-of
    (lambda () (values symbol-type (force gen:symbol)))
    (lambda () (values gensym-symbol-type (force gen:symbol-gensym)))
    (lambda () (values nongensym-symbol-type (force gen:symbol-not-gensym)))
    (lambda () (values number-type (force (gen:fixnum -1000 1000))))
    (lambda () (values number-type (force (gen:flonum -1000.0 1000.0))))
    (lambda () (values integer-type (force (gen:fixnum -1000 1000))))
    (lambda () (values float-type (force (gen:flonum -1000.0 1000.0))))
    (lambda () (values negative-integer-type (force (gen:fixnum -1000 -1))))
    (lambda () (values positive-integer-type (force (gen:fixnum 1 1000))))
    (lambda () (values nonpositive-integer-type (force (gen:fixnum -1000 0))))
    (lambda () (values nonnegative-integer-type (force (gen:fixnum 0 1000))))
    (lambda () (values nonpositive-float-type (force (gen:flonum -1000.0 0.0))))
    (lambda () (values nonnegative-float-type (force (gen:flonum 0.0 1000.0))))
    (lambda () (values char-type (force gen:char)))
    (lambda () (values string-type (force (gen:string 5))))
    (lambda () (values boolean-type (force gen:boolean)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t x) (gen:type>)])
    (assert (core:state? (default-type-predicate t x core:initial-state)))))

(define gen:type/>
  (gen:one-of
    (lambda () (values symbol-type (force (gen:fixnum -1000 1000))))
    (lambda () (values symbol-type (force (gen:flonum -1000.0 1000.0))))
    (lambda () (values symbol-type (force (gen:string 3))))
    (lambda () (values symbol-type (force gen:char)))
    (lambda () (values symbol-type (force gen:boolean)))
    (lambda () (values gensym-symbol-type (force gen:symbol-not-gensym)))
    (lambda () (values nongensym-symbol-type (force gen:symbol-gensym)))
    (lambda ()
      (values
        (force
          (gen:elem-of
            number-type
            integer-type
            float-type
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type
            nonpositive-float-type
            nonnegative-float-type))
        (force
          (gen:one-of
            gen:char
            gen:boolean
            (gen:string 3)))))
    (lambda () (values integer-type (force (gen:flonum -1000.0 1000.0))))
    (lambda () (values float-type (force (gen:fixnum -1000 1000))))
    (lambda () (values negative-integer-type (force (gen:fixnum 0 1000))))
    (lambda () (values positive-integer-type (force (gen:fixnum -1000 0))))
    (lambda () (values nonpositive-integer-type (force (gen:fixnum 1 1000))))
    (lambda () (values nonnegative-integer-type (force (gen:fixnum -1000 -1))))
    (lambda () (values nonpositive-float-type (force (gen:flonum 0.001 1000.0))))
    (lambda () (values nonnegative-float-type (force (gen:flonum -1000.0 -0.001))))
    (lambda ()
      (values char-type
              (force
                (gen:one-of
                  (gen:fixnum -1000 1000)
                  (gen:flonum -1000.0 1000.0)
                  (gen:string 3)
                  gen:boolean
                  gen:symbol-not-gensym
                  gen:symbol-gensym))))
    (lambda ()
      (values string-type
              (force
                (gen:one-of
                  (gen:fixnum -1000 1000)
                  (gen:flonum -1000.0 1000.0)
                  gen:char
                  gen:boolean
                  gen:symbol-not-gensym
                  gen:symbol-gensym))))
    (lambda ()
      (values boolean-type
              (force
                (gen:one-of
                  (gen:fixnum -1000 1000)
                  (gen:flonum -1000.0 1000.0)
                  (gen:string 3)
                  gen:char
                  gen:symbol-not-gensym
                  gen:symbol-gensym))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t x) (gen:type/>)])
    (assert (not (default-type-predicate t x core:initial-state)))))

(define gen:type
  (gen:elem-of
    symbol-type
    gensym-symbol-type
    nongensym-symbol-type
    number-type
    integer-type
    float-type
    negative-integer-type
    positive-integer-type
    nonpositive-integer-type
    nonnegative-integer-type
    nonpositive-float-type
    nonnegative-float-type
    char-type
    string-type
    boolean-type))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([t0 (force gen:type)])
    (assert (equal? (default-type-unifier t0 t0) t0))))

(define gen:type>=
  (gen:one-of
    (lambda () (values symbol-type (force (gen:elem-of symbol-type gensym-symbol-type nongensym-symbol-type))))
    (lambda () (values gensym-symbol-type gensym-symbol-type))
    (lambda () (values nongensym-symbol-type nongensym-symbol-type))
    (lambda ()
      (values
        number-type
        (force
          (gen:elem-of
            number-type
            integer-type
            float-type
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type
            nonpositive-float-type
            nonnegative-float-type))))
    (lambda ()
      (values
        integer-type
        (force
          (gen:elem-of
            integer-type
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type))))
    (lambda ()
      (values
        float-type
        (force
          (gen:elem-of
            float-type
            nonpositive-float-type
            nonnegative-float-type))))
    (lambda ()
      (values
        nonpositive-integer-type
        (force
          (gen:elem-of
            nonpositive-integer-type
            negative-integer-type))))
    (lambda ()
      (values
        nonnegative-integer-type
        (force
          (gen:elem-of
            nonnegative-integer-type
            positive-integer-type))))
    (lambda () (values char-type char-type))
    (lambda () (values string-type string-type))
    (lambda () (values boolean-type boolean-type))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let-values ([(t0 t1) (gen:type>=)])
    (assert (equal? (assert (default-type-unifier t0 t1)) t1))
    (assert (equal? (assert (default-type-unifier t1 t0)) t1)))
  (let*  ([lower-bound-a (force (gen:fixnum -10 10))]
          [lower-bound-b (+ lower-bound-a (force (gen:fixnum 0 10)))]
          [upper-bound-a (+ lower-bound-b (force (gen:fixnum 0 10)))]
          [upper-bound-b (+ upper-bound-a (force (gen:fixnum 0 10)))])
    (let ([t0 (make-number-type #t (force (gen:elem-of lower-bound-a lower-bound-b)) upper-bound-a)]
          [t1 (make-number-type #t lower-bound-b (force (gen:elem-of upper-bound-a upper-bound-b)))]
          [t (make-number-type #t lower-bound-b upper-bound-a)])
      (assert (equal? (assert (default-type-unifier t0 t1)) t))
      (assert (equal? (assert (default-type-unifier t1 t0)) t)))))

(define gen:type/>=
  (gen:one-of
    (lambda ()
      (values
        symbol-type
        (force
          (gen:elem-of
            number-type
            integer-type
            float-type
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type
            nonpositive-float-type
            nonnegative-float-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        gensym-symbol-type
        (force
          (gen:elem-of
            nongensym-symbol-type
            number-type
            integer-type
            float-type
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type
            nonpositive-float-type
            nonnegative-float-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        integer-type
        (force
          (gen:elem-of
            nongensym-symbol-type
            float-type
            nonpositive-float-type
            nonnegative-float-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        float-type
        (force
          (gen:elem-of
            negative-integer-type
            positive-integer-type
            nonpositive-integer-type
            nonnegative-integer-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        negative-integer-type
        (force
          (gen:elem-of
            positive-integer-type
            nonnegative-integer-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        positive-integer-type
        (force
          (gen:elem-of
            nonpositive-float-type
            nonnegative-float-type
            char-type
            string-type
            boolean-type))))
    (lambda ()
      (values
        char-type
        (force
          (gen:elem-of
            string-type
            boolean-type))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 1000))
  (let-values ([(t0 t1) (gen:type/>=)])
    (assert (not (default-type-unifier t0 t1)))
    (assert (not (default-type-unifier t1 t0)))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)]
          [v0 (force gen:atomic-value)]
          [v1 (force gen:atomic-value)])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (cons y z) state))
                        (lambda (state) (core:type-of x (make-list-type) state))
                        (lambda (state) (core:unify z (cons v0 w) state))
                        (lambda (state) (core:unify w '() state))
                        (lambda (state) (core:unify y v1 state)))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state)
                          (list v1 v0))))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
            [y (core:make-var 'y)]
            [z (core:make-var 'z)]
            [w (core:make-var 'w)]
          [v0 (force gen:atomic-value)]
          [v1 (force gen:atomic-value)])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (cons y z) state))
                        (lambda (state) (core:type-of x (make-list-type) state))
                        (lambda (state) (core:unify z (cons v0 w) state))
                        (lambda (state) (core:unify y v1 state)))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state)
                          (cons* v1 v0 w))))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
            [y (core:make-var 'y)]
            [z (core:make-var 'z)]
            [w (core:make-var 'w)]
          [v0 (force (gen:fixnum 1 1000))]
          [v1 (force (gen:fixnum 1 1000))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (cons y z) state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-list-type integer-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-list-type nonnegative-integer-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-list-type #f) state)))
                            (lambda () (lambda (state) state))))
                        (lambda (state) (core:type-of x (make-list-type positive-integer-type) state))
                        (lambda (state) (core:unify z (cons v0 w) state))
                        (lambda (state) (core:unify w '() state))
                        (lambda (state) (core:unify y v1 state)))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state)
                          (list v1 v0))))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)])
      (let-values ([(v0 v1 v2)
                      ((gen:one-of
                        (lambda ()
                          (values (force (gen:fixnum -1000 1000))
                                  (force (gen:flonum 0.0 1000.0))
                                  '()))
                        (lambda ()
                          (values (force (gen:flonum 0.0 1000.0))
                                  (force (gen:fixnum -1000 1000))
                                  '()))
                        (lambda ()
                          (values (force (gen:flonum 0.0 1000.0))
                                  (force (gen:flonum 0.0 1000.0))
                                  (append (force (gen:list-of (random 5) (gen:flonum 0.0 1000.0)))
                                          (list (force (gen:fixnum -1000 1000)))
                                          (force (gen:list-of (random 5) (gen:flonum 0.0 1000.0))))))
                        (lambda ()
                          (values (force (gen:flonum 0.0 1000.0))
                                  (force (gen:flonum 0.0 1000.0))
                                  (force (gen:flonum 0.0 1000.0))))
                        (lambda ()
                          (values (force (gen:flonum 0.0 1000.0))
                                  (force (gen:flonum -1000.0 -0.001))
                                  '()))
                        (lambda ()
                          (values (force (gen:flonum -1000.0 -0.001))
                                  (force (gen:flonum 0.0 1000.0))
                                  '()))))])
        (let ([program
                (force
                  (gen:program
                    (list (lambda (state) (core:unify x (cons y z) state))
                          (lambda (state) (core:type-of x (make-list-type float-type) state))
                          (lambda (state) (core:type-of x (make-list-type nonnegative-float-type) state))
                          (lambda (state) (core:unify z (cons v0 w) state))
                          (lambda (state) (if v2 (core:unify w v2 state) state))
                          (lambda (state) (core:unify y v1 state)))))])
          (assert (not (program core:initial-state))))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)]
          [v0 (force (gen:fixnum -1000 -1))]
          [v1 (force (gen:fixnum -1000 -1))]
          [v2 (force (gen:fixnum -1000 -1))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (cons y z) state))
                        (lambda (state) (core:type-of x (make-list-type negative-integer-type) state))
                        (lambda (state) (core:unify z (list v1 w) state))
                        (lambda (state) (core:unify w v2 state))
                        (lambda (state) (core:unify y v0 state)))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state) (list v0 v1 v2)))
          (assert (equal? (core:walk y state) v0))
          (assert (equal? (core:walk z state) (list v1 v2)))
          (assert (equal? (core:walk w state) v2)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)]
          [v0 (force (gen:fixnum -1000 1000))]
          [v1 (force (gen:fixnum -1000 1000))]
          [v2 (force (gen:fixnum -1000 1000))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (cons y z) state))
                        (lambda (state) (core:type-of x (make-list-type negative-integer-type) state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-list-type nonnegative-integer-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-list-type string-type) state)))))
                        (lambda (state) (core:unify z (list v1 w) state))
                        (lambda (state) (core:unify w v2 state))
                        (lambda (state) (core:unify y v0 state)))))])
        (assert (not (program core:initial-state)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)]
          [v0 (force (gen:fixnum 1 1000))]
          [v1 (force (gen:fixnum 1 1000))]
          [v2 (force (gen:fixnum 1 1000))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x (vector y z v0 w) state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-vector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type #f 3) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type #f 2 6) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type 0 5) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) state))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type #f 4) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type #f 1 5) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type positive-integer-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type 1 8) state)))))
                        (lambda (state) (core:unify z v1 state))
                        (lambda (state) (core:unify w v2 state)))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state) (vector y v1 v0 v2)))
          (assert (equal? (core:walk y state) y))
          (assert (equal? (core:walk z state) v1))
          (assert (equal? (core:walk w state) v2)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [y (core:make-var 'y)]
          [z (core:make-var 'z)]
          [w (core:make-var 'w)]
          [v0 (force (gen:fixnum 1 1000))]
          [v1 (force (gen:fixnum 1 1000))]
          [v2 (force (gen:fixnum 1 1000))])
      (let ([program
              (force
                (gen:program
                  (force
                    (gen:one-of
                      (lambda ()
                        (list (lambda (state) (core:unify x (vector y z v0 w) state))
                              (force
                                (gen:one-of
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type #f 1 3) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type positive-integer-type 1 3) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type negative-integer-type) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type 5) state)))))
                              (lambda (state) (core:unify z v1 state))
                              (lambda (state) (core:unify w v2 state))))
                      (lambda ()
                        (list (lambda (state) (core:unify x (list y z w) state))
                              (force
                                (gen:one-of
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type #f 1 3) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type positive-integer-type 1 3) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type negative-integer-type) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type 5) state)))))
                              (lambda (state) (core:unify z v1 state))
                              (lambda (state) (core:unify w v2 state))))
                      (lambda ()
                        (list (lambda (state) (core:unify x (vector y z v0 w) state))
                              (force
                                (gen:one-of
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type #f 10 11) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type #f 1 7) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type positive-integer-type 1 7) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type negative-integer-type 1 7) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type integer-type 1 7) state)))))
                              (force
                                (gen:one-of
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type nonpositive-integer-type 2 9) state)))
                                  (lambda () (lambda (state) (core:type-of x (make-vector-type negative-integer-type 2 9) state)))))
                              (lambda (state) (core:unify z v1 state))
                              (lambda (state) (core:unify w v2 state))))))))])
        (assert (not (program core:initial-state)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (list->fxvector (force (gen:list-of 4 (gen:fixnum -1000 1000))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 3) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 1 5) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 0 4) state))))))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state) v)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (list->fxvector (force (gen:list-of 4 (gen:fixnum -1000 1000))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 5) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 1 3) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-fxvector-type 0 4) state))))))))])
        (assert (not (program core:initial-state)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (list->flvector (force (gen:list-of 4 (gen:flonum -1000.0 1000.0))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 3) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 1 5) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 0 4) state))))))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state) v)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (list->flvector (force (gen:list-of 4 (gen:flonum -1000.0 1000.0))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 5) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 1 3) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-flvector-type 0 4) state))))))))])
        (assert (not (program core:initial-state)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (u8-list->bytevector (force (gen:list-of 4 (gen:fixnum #x00 #xFF))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 3) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 1 5) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 0 4) state))))))))])
        (let ([state (program core:initial-state)])
          (assert (core:state? state))
          (assert (equal? (core:walk x state) v)))))))

(parameterize  ([core:type-predicate default-type-predicate]
                [core:type-unifier default-type-unifier])
  (do ([i 0 (fx1+ i)])
      ((fx>= i 100))
    (let ([x (core:make-var 'x)]
          [v (u8-list->bytevector (force (gen:list-of 4 (gen:fixnum #x00 #xFF))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (core:unify x v state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 5) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 1 3) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 1) state)))
                            (lambda () (lambda (state) (core:type-of x (make-bytevector-type 0 4) state))))))))])
        (assert (not (program core:initial-state)))))))

(define (gen:disjoint-types n)
  (gen:list-of-unique (min (max n 0) 6)
    (gen:elem-of
      symbol-type
      integer-type
      float-type
      char-type
      string-type
      boolean-type)))

(define (gen:value-of type)
  (cond [(equal? type symbol-type) gen:symbol]
        [(equal? type integer-type) (gen:fixnum -1000 1000)]
        [(equal? type float-type) (gen:flonum -1000.0 1000.0)]
        [(equal? type char-type) gen:char]
        [(equal? type string-type) (gen:string 3)]
        [(equal? type boolean-type) gen:boolean]
        [else (assertion-violationf 'gen:value-of "unsupported type ~s" type)]))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (list (make-number-type #t 2 10)
                          (make-number-type #t 12 20))
                    '(55 66))
                  (make-number-type #t 18 60))
                (make-union-type
                  (list (make-number-type #t 18 20))
                  '(55))))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (list (make-number-type #t 2 10)
                          (make-number-type #t 12 20))
                    '(55 66))
                  (make-number-type #t 0 50))
                (make-union-type
                  (list (make-number-type #t 2 10)
                        (make-number-type #t 12 20))
                  '())))

(assert (equal? (default-type-unifier
                  (make-union-type (list symbol-type integer-type float-type char-type) '())
                  (make-union-type (list float-type char-type string-type boolean-type) '()))
                (make-union-type (list float-type char-type) '())))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (list (make-number-type #t 2 10)
                          (make-number-type #t 12 20))
                    '(55 66))
                  (make-union-type
                    (list (make-number-type #t 5 16)
                          (make-number-type #t 18 60))
                    '(66)))
                (make-union-type
                  (list (make-number-type #t 5 10)
                        (make-number-type #t 12 16)
                        (make-number-type #t 18 20))
                  '(55 66))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let*  ([ts0 (force (gen:disjoint-types (fx+ (random 4) 4)))]
          [t0 (make-union-type ts0 '())])
    (let* ([t1 (car ts0)] [v (force (gen:value-of t1))])
      (assert (eq? (default-type-predicate t0 v core:initial-state) core:initial-state))
      (assert (equal? (default-type-unifier t0 t1) t1))
      (assert (equal? (default-type-unifier t1 t0) t1)))
    (let ([t1 (make-union-type (force (gen:list-of-unique (fx+ (random 3) 2) (apply gen:elem-of ts0))) '())])
      (assert (equal? (default-type-unifier t0 t1) t1))
      (assert (equal? (default-type-unifier t1 t0) t1)))
    (let ([t1 (force (apply gen:elem-of ts0))])
      (assert (equal? (default-type-unifier t0 (make-union-type (list t1) '())) t1))
      (assert (equal? (default-type-unifier (make-union-type (list t1) '()) t0) t1)))
    (let ([t1 (make-union-type '() (force (gen:list-of-unique (fx1+ (random 3)) (apply gen:one-of (map gen:value-of ts0)))))])
      (assert (equal? (default-type-unifier t0 t1) t1))
      (assert (equal? (default-type-unifier t1 t0) t1)))))
