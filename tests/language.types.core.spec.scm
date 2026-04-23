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

(define gen:value-type-symbol-set (apply gen:elem-of (map (~~> (gensym)) (iota 50))))

(define gen:value-type-value
  (gen:one-of
    gen:char
    gen:value-type-symbol-set
    (gen:string 10)
    (gen:fixnum -100 100)
    (gen:flonum -100.0 100.0)
    (lambda () '())
    (lambda () #t)
    (lambda () #f)))

(define (gen:value-type)
  (make-value-type (gen:value-type-value)))

(define (gen:type-union)
  (apply type-union (force (gen:list-of (random 5) gen:type))))

(define gen:nominal-type-identifier-set (apply gen:elem-of (map (~~> (gensym)) (iota 50))))

(define (gen:nominal-type)
  (make-nominal-type
    (gen:nominal-type-identifier-set)
    (force (gen:list-of (random 5) gen:type))
    (force (gen:list-of (random 5) gen:type))))

(define gen:type-refinement-identifier-set (apply gen:elem-of (map (~~> (gensym)) (iota 50))))

(define (gen:type-refinement)
  (make-type-refinement
    (gen:type-refinement-identifier-set)
    (random 100)))

(define (gen:refined-type)
  (make-refined-type
    (gen:type)
    (force (gen:list-of-unique (fx1+ (random 5)) gen:type-refinement))))

(define (gen:procedure-type)
  (make-procedure-type
    (force (gen:list-of (random 5) gen:type))
    (random-one-of
      #f
      (gen:type))
    (gen:type)))

(define gen:type
  (gen:one-of
    gen:value-type
    gen:value-type
    gen:value-type
    gen:value-type
    gen:value-type
    gen:value-type
    gen:value-type
    make-any-type
    make-empty-type
    gen:nominal-type
    gen:refined-type
    gen:type-union
    gen:procedure-type))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (assert (type? (gen:type)))
    (assert (not (type? (gen:type-refinement))))))

(define gen:theory:type>=
  (gen:one-of
    (lambda () (let ([t (gen:type)]) (cons t t)))
    (lambda () (cons (make-any-type) (gen:type)))
    (lambda () (cons (gen:type) (make-empty-type)))
    (lambda ()
      (let loop ([t0s '()] [t1s '()] [alist-t0/t1 (force (gen:list-of (random 5) gen:theory:type>=))])
        (if (null? alist-t0/t1)
            (cons (apply type-union t0s)
                  (apply type-union (force (gen:list-of (random 5) (apply gen:elem-of t1s)))))
            (loop (cons (caar alist-t0/t1) t0s)
                  (cons (cdar alist-t0/t1) t1s)
                  (cdr alist-t0/t1)))))
    (lambda ()
      (let ([t (gen:type)])
        (cons t (make-refined-type t (force (gen:list-of-unique (fx1+ (random 5)) gen:type-refinement))))))
    (lambda ()
      (let ([t (gen:type)]
            [refinements (force (gen:list-of-unique (fx1+ (random 5)) gen:type-refinement))])
        (cons (make-refined-type t (force (gen:list-of-unique (fx1+ (random 4)) (apply gen:elem-of refinements))))
              (make-refined-type t refinements))))
    (lambda ()
      (let loop ([arg-t0s '()] [arg-t1s '()] [alist-t0/t1 (force (gen:list-of (random 5) gen:theory:type>=))])
        (if (null? alist-t0/t1)
            (let ([ret-t0/ret-t1 (gen:theory:type>=)])
              (random-one-of
                (cons (make-procedure-type arg-t1s #f (car ret-t0/ret-t1))
                      (make-procedure-type arg-t0s #f (cdr ret-t0/ret-t1)))
                (let ([rest-t0/rest-t1 (gen:theory:type>=)])
                  (cons (make-procedure-type arg-t1s (cdr rest-t0/rest-t1) (car ret-t0/ret-t1))
                        (make-procedure-type arg-t0s (car rest-t0/rest-t1) (cdr ret-t0/ret-t1))))
                (cons (make-procedure-type arg-t1s #f (car ret-t0/ret-t1))
                      (make-procedure-type arg-t0s (gen:type) (cdr ret-t0/ret-t1)))
                (let loop ([arg-t0s (reverse arg-t0s)] [rest-t0 '()] [n (random (length arg-t0s))])
                  (if (fxzero? n)
                      (cons (make-procedure-type arg-t1s #f (car ret-t0/ret-t1))
                            (make-procedure-type
                              (reverse arg-t0s)
                              (apply type-union rest-t0)
                              (cdr ret-t0/ret-t1)))
                      (loop (cdr arg-t0s)
                            (cons (car arg-t0s) rest-t0)
                            (fx1- n))))))
            (loop (cons (caar alist-t0/t1) arg-t0s)
                  (cons (cdar alist-t0/t1) arg-t1s)
                  (cdr alist-t0/t1)))))))

(define gen:theory:type>/=
  (letrec  ([gen:non-empty
              (gen:one-of
                gen:value-type
                gen:value-type
                gen:value-type
                gen:value-type
                gen:value-type
                gen:nominal-type
                make-any-type
                (lambda ()
                  (make-refined-type
                    (gen:non-empty)
                    (force (gen:list-of-unique (fx1+ (random 5)) gen:type-refinement))))
                (lambda () (apply type-union (force (gen:list-of (fx1+ (random 5)) gen:non-empty))))
                gen:procedure-type)]
            [gen:not-any
              (gen:one-of
                gen:value-type
                gen:value-type
                gen:value-type
                gen:value-type
                gen:value-type
                gen:nominal-type
                make-empty-type
                gen:refined-type
                (lambda () (apply type-union (force (gen:list-of (fx1+ (random 5)) gen:not-any))))
                gen:procedure-type)])
    (gen:one-of
      (lambda ()
        (cons (make-empty-type)
              (gen:non-empty)))
      (lambda ()
        (cons (gen:not-any)
              (make-any-type))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 200 (fx1- i)])
      ((fxzero? i))
    (let ([t0/t1 (gen:theory:type>=)])
      (assert (state? (type>= (car t0/t1) (cdr t0/t1)))))
    (let ([t0/t1 (gen:theory:type>/=)])
      (assert (not (type>= (car t0/t1) (cdr t0/t1)))))))
