#!chezscheme

(import (chezscheme)
        (language types core)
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
; TODO nominal-type
; TODO procedure-type
; TODO case-procedure-type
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
      (let ([t0 (parameterize ([random-seed rs])
                  (gen:value-type))]
            [t1 (parameterize ([random-seed rs])
                  (gen:value-type))])
        (assert (equal? t0 t1))
        (assert (= (equal-hash t0) (equal-hash t1))))
      (let-values ([(t0 t1) (apply values (force (gen:list-of-unique 2 gen:value-type)))])
        (assert (not (= (equal-hash t0) (equal-hash t1))))))))

(define gen:type-refinement
  (let ([identifier (apply gen:elem-of (map (~~> (gensym "refinement")) (iota 20)))]
        [parameter  (gen:one-of
                      (lambda () '())
                      gen:char
                      (gen:string 5)
                      (gen:fixnum -100 100)
                      (gen:flonum -100.0 100.0))])
    (lambda () (make-type-refinement (force identifier) (force parameter) #f))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([rs (+ 1000 (random 1000000))])
      (let ([r0 (parameterize ([random-seed rs])
                  (gen:type-refinement))]
            [r1 (parameterize ([random-seed rs])
                  (gen:type-refinement))])
        (assert (equal? r0 r1))
        (assert (= (equal-hash r0) (equal-hash r1)))))))

(let ([identifier '#:refinement])
  (assert (=  (equal-hash (make-type-refinement identifier #\a #f))
              (equal-hash (make-type-refinement identifier 97 #f)))))

(define gen:nominal-symbol-set0
  (apply gen:elem-of (map (~~> (gensym "set0-nom")) (iota 20))))

(define gen:nominal-symbol-set1
  (apply gen:elem-of (map (~~> (gensym "set1-nom")) (iota 20))))

(define (gen:nominal-type-set0)
  (make-nominal-type (force gen:nominal-symbol-set0) '() '() #f #f))

(define (gen:nominal-type-set1)
  (make-nominal-type (force gen:nominal-symbol-set1) '() '() #f #f))

(define gen:base-type
  (gen:one-of
    gen:value-type
    gen:nominal-type-set0))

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
