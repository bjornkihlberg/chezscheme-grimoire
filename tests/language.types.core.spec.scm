#!chezscheme

(import (chezscheme)
        (language types core)
        (hash-set)
        (hash-map)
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
; DONE quantified-type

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
        (assert (= (equal-hash t0) (equal-hash t1)))))))

(define gen:type-refinement
  (let ([gen:identifier (apply gen:elem-of (map (~~> (gensym "refinement")) (iota 50)))]
        [gen:parameter (gen:fixnum -10000 10000)])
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
        (assert (= (equal-hash r0) (equal-hash r1)))))))

(let ([identifier '#:refinement])
  (assert (=  (equal-hash (make-type-refinement identifier #\a #f))
              (equal-hash (make-type-refinement identifier 97 #f)))))

(define gen-tree-max-depth
  (make-parameter 3
    (lambda (gen-tree-max-depth)
      (assert (fixnum? gen-tree-max-depth))
      (fxmax 0 gen-tree-max-depth))))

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
              (force (gen:list-of (random 3) gen:type))
              (force (gen:list-of (random 3) gen:type))
              #f
              (force gen:refinement)))))))

(parameterize ([random-seed (+ 1000 (random 1000000))] [gen-tree-max-depth 0])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([r0 (parameterize ([random-seed rs]) (force gen:nominal-type))]
            [r1 (parameterize ([random-seed rs]) (force gen:nominal-type))])
        (assert (equal? r0 r1))
        (assert (= (equal-hash r0) (equal-hash r1)))))))

(define (gen:procedure-type arity gen:rest-type)
  (lambda ()
    (parameterize ([gen-tree-max-depth (fx1- (gen-tree-max-depth))])
      (make-procedure-type
        (force (gen:list-of arity gen:type))
        (and gen:rest-type (force gen:rest-type))
        (force gen:type)))))

(define (gen:case-procedure-type rest-type?)
  (lambda ()
    (do  ([i (fx+ (random 4) 2) (fx1- i)]
          [arity (random 2) (fx+ arity (fx1+ (random 2)))]
          [arities '() (cons arity arities)])
        ((fxzero? i)
          (parameterize ([gen-tree-max-depth (fx1- (gen-tree-max-depth))])
            (make-case-procedure-type
              (fold-left
                (lambda (cases arity)
                  (cons (random-one-of  (force (gen:procedure-type arity #f))
                                        (force (gen:quantified-procedure-type arity #f)))
                        cases))
                (if (and rest-type? (fxpositive? (gen-tree-max-depth)) (random-one-of #t #f))
                    (list (random-one-of  (force (gen:quantified-procedure-type (random 5) gen:type))
                                          (force (gen:procedure-type (random 5) gen:type))))
                    '())
                arities)))))))

(define type-var-environment
  (make-parameter '()
    (lambda (type-var-environment)
      (assert (list? type-var-environment))
      (for-each (lambda (t) (assert (type? t)))
                type-var-environment)
      type-var-environment)))

(define (gen:quantified-nominal-type)
  (let ([arity (fx1+ (random 5))]
        [rs (fx+ 1234 (random 123456789))])
    (make-quantified-type
      (random-one-of 'for-all 'exists)
      (make-arity-wrapper-procedure
        (lambda type-vars
          (parameterize  ([type-var-environment (append type-vars (type-var-environment))]
                          [random-seed rs]
                          [gen-tree-max-depth (fx1- (gen-tree-max-depth))])
            (force gen:nominal-type)))
        (fxarithmetic-shift-left 1 arity)
        #f))))

(define (gen:quantified-procedure-type n gen:rest-type)
  (lambda ()
    (let ([arity (fx1+ (random 5))]
          [rs (fx+ 1234 (random 123456789))])
      (make-quantified-type
        (random-one-of 'for-all 'exists)
        (make-arity-wrapper-procedure
          (lambda type-vars
            (parameterize  ([type-var-environment (append type-vars (type-var-environment))]
                            [random-seed rs]
                            [gen-tree-max-depth (fx1- (gen-tree-max-depth))])
              (force (gen:procedure-type n gen:rest-type))))
          (fxarithmetic-shift-left 1 arity)
          #f)))))

(define (gen:quantified-type)
  (force
    (gen:one-of
      gen:quantified-nominal-type
      (gen:quantified-procedure-type (random 5) (rest-type-gen)))))

(define (rest-type-gen)
  (lambda ()
    (if (fxzero? (gen-tree-max-depth))
        #f
        (random-one-of
          #f
          (force gen:type)))))

(define (gen:type)
  (force
    (if (fxzero? (gen-tree-max-depth))
        (gen:one-of
          gen:value-type
          gen:nominal-type
          (and (pair? (type-var-environment))
            (apply gen:elem-of (type-var-environment))))
        (gen:one-of
          gen:value-type
          gen:value-type
          gen:value-type
          gen:value-type
          gen:value-type
          gen:nominal-type
          (lambda () (force (gen:procedure-type (random 5) (rest-type-gen))))
          (lambda () (force (gen:case-procedure-type #t)))
          gen:quantified-nominal-type
          (and (pair? (type-var-environment))
            (apply gen:elem-of (type-var-environment)))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([t0 (parameterize ([random-seed rs]) (force gen:type))]
            [t1 (parameterize ([random-seed rs]) (force gen:type))])
        (assert (type? t0))
        (assert (type? t1))
        (assert (equal? t0 t1))
        (assert (= (equal-hash t0) (equal-hash t1)))))))
