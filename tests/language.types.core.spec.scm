#!chezscheme

(import (chezscheme)
        (language types core)
        (hash-set)
        (only (utilities) ~> ~~>)
        (tests generator)
        (dbg))

(print-gensym 'pretty)

(random-seed 1234567)

(define-syntax random-one-of
  (syntax-rules ()
    [(_ e0 e1 e* ...)
      (force (gen:one-of (lambda () e0) (lambda () e1) (lambda () e*) ...))]))

; test hashing and equality:
; DONE value-type
; DONE type-refinement
; DONE any-type
; DONE empty-type
; TODO one-of-type
; DONE nominal-type
; DONE procedure-type
; DONE case-procedure-type
; TODO quantified-type

(assert (equal? (make-any-type) (make-any-type)))
(assert (= (equal-hash (make-any-type)) (equal-hash (make-any-type))))

(assert (equal? (make-empty-type) (make-empty-type)))
(assert (= (equal-hash (make-empty-type)) (equal-hash (make-empty-type))))

(define gen:value-type
  (gen:one-of
    (lambda () (make-value-type '()))
    (lambda () (make-value-type (force gen:char)))
    (lambda () (make-value-type (force (gen:string 5))))
    (lambda () (make-value-type (force (gen:fixnum -100 100))))
    (lambda () (make-value-type (force (gen:flonum -100.0 100.0))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([t0 (parameterize ([random-seed rs]) (force gen:value-type))]
            [t1 (parameterize ([random-seed rs]) (force gen:value-type))])
        (assert (equal? t0 t1))
        (assert (= (equal-hash t0) (equal-hash t1)))))
    (let-values ([(t0 t1) (apply values (force (gen:list-of-unique 2 gen:value-type)))])
      (assert (not (= (equal-hash t0) (equal-hash t1)))))))

(define gen:type-refinement
  (let ([gen:identifier (apply gen:elem-of (map (~~> (gensym "refinement")) (iota 20)))]
        [gen:parameter (gen:fixnum -100 100)])
    (lambda ()
      (make-type-refinement
        (force gen:identifier)
        (force gen:parameter)
        #f))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([r0 (parameterize ([random-seed rs]) (force gen:type-refinement))]
            [r1 (parameterize ([random-seed rs]) (force gen:type-refinement))])
        (assert (equal? r0 r1))
        (assert (= (equal-hash r0) (equal-hash r1)))))
    (let-values ([(r0 r1) (apply values (force (gen:list-of-unique 2 gen:type-refinement)))])
      (assert (not (= (equal-hash r0) (equal-hash r1)))))))

(let ([identifier '#:refinement])
  (assert (=  (equal-hash (make-type-refinement identifier #\a #f))
              (equal-hash (make-type-refinement identifier 97 #f)))))

(define gen-tree-max-depth
  (make-parameter 5
    (lambda (gen-tree-max-depth)
      (assert (fixnum? gen-tree-max-depth))
      (assert (fxnonnegative? gen-tree-max-depth))
      gen-tree-max-depth)))

(define gen:nominal-type
  (let ([gen:identifier (apply gen:elem-of (map (~~> (gensym "nominal")) (iota 20)))]
        [gen:refinement (gen:one-of
                          (lambda () (apply hash-set (force (gen:list-of-unique (fx1+ (random 5)) gen:type-refinement))))
                          (lambda () #f))])
    (lambda ()
      (if (fxzero? (gen-tree-max-depth))
          (make-nominal-type (force gen:identifier) '() '() #f #f)
          (parameterize ([gen-tree-max-depth (fx1- (gen-tree-max-depth))])
            (make-nominal-type
              (force gen:identifier)
              (force (gen:list-of (random 5) gen:type))
              (force (gen:list-of (random 5) gen:type))
              #f
              (force gen:refinement)))))))

(parameterize ([random-seed (+ 1000 (random 1000000))] [gen-tree-max-depth 0])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([r0 (parameterize ([random-seed rs]) (force gen:nominal-type))]
            [r1 (parameterize ([random-seed rs]) (force gen:nominal-type))])
        (assert (equal? r0 r1))
        (assert (= (equal-hash r0) (equal-hash r1)))))
    (let-values ([(r0 r1) (apply values (force (gen:list-of-unique 2 gen:nominal-type)))])
      (assert (not (= (equal-hash r0) (equal-hash r1)))))))

(define (gen:procedure-type arity gen:rest-type)
  (lambda ()
    (if (fxzero? (gen-tree-max-depth))
        (make-procedure-type '() #f (force gen:type))
        (parameterize ([gen-tree-max-depth (fx1- (gen-tree-max-depth))])
          (make-procedure-type
            (force (gen:list-of arity gen:type))
            (and gen:rest-type (force gen:rest-type))
            (force gen:type))))))

(define (gen:case-procedure-type gen:rest-type)
  (lambda ()
    (do  ([i (fx+ (random 5) 2) (fx1- i)]
          [arity (random 3) (fx+ arity (fx1+ (random 3)))]
          [arities '() (cons arity arities)])
        ((fxzero? i)
          (make-case-procedure-type
            (fold-left
              (lambda (cases arity)
                (cons (force (gen:procedure-type arity #f)) cases))
              (cond [(force gen:rest-type) => (~~> (list (force (gen:procedure-type (random 5) (delay <>)))))]
                    [else '()])
              arities))))))

(define rest-type-gen
  (delay
    (gen:one-of
      (lambda () #f)
      gen:type)))

(define (gen:type)
  (force
    (if (fxzero? (gen-tree-max-depth))
        (gen:one-of
          gen:value-type
          gen:nominal-type)
        (gen:one-of
          gen:value-type
          gen:value-type
          gen:value-type
          gen:value-type
          gen:value-type
          gen:nominal-type
          (lambda () (force (gen:procedure-type (random 5) (rest-type-gen))))
          (lambda () (force (gen:case-procedure-type (rest-type-gen))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([t0 (parameterize ([random-seed rs]) (force gen:type))]
            [t1 (parameterize ([random-seed rs]) (force gen:type))])
        (assert (equal? t0 t1))
        (assert (= (equal-hash t0) (equal-hash t1)))))
    (let-values ([(t0 t1) (apply values (force (gen:list-of-unique 2 gen:type)))])
      (assert (not (= (equal-hash t0) (equal-hash t1)))))))

#;
(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([t (force gen:base-type)])
      (assert (state? (type>= (make-any-type) t)))
      (assert (state? (type>= t (make-empty-type))))
      (assert (state? (type>= t t))))))

#;
(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([t0 (force gen:nominal-type-set0)] [t1 (force gen:nominal-type-set1)])
      (assert (not (type>= t0 t1)))
      (assert (not (type>= t1 t0))))))

#;
(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let*  ([t1s (force (gen:list-of-unique (fx1+ (random 10)) gen:base-type))]
            [t0 (apply type-union t1s)])
      (for-each (lambda (t1) (assert (state? (type>= t0 t1))))
                t1s))))
