#!chezscheme

(import (chezscheme)
        (language types core)
        (only (utilities) ~> ~~>)
        (tests generator)
        (dbg))

(print-gensym 'pretty)

(random-seed 1234567)

(define gen:symbol-set0 (apply gen:elem-of (map (~~> (gensym)) (iota 50))))
(define gen:symbol-set1 (apply gen:elem-of (map (~~> (gensym)) (iota 50))))

(define gen:value-type-value
  (gen:one-of
    gen:char
    gen:symbol-set0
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
    gen:type-union))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (assert (type? (gen:type)))))

(define gen:types>=
  (gen:one-of
    (lambda () (let ([t (gen:type)]) (cons t t)))
    (lambda () (cons (make-any-type) (gen:type)))
    (lambda () (cons (gen:type) (make-empty-type)))
    (lambda ()
      (let loop ([t0s '()] [t1s '()] [alist-t0/t1 (gen:list-of (random 5) gen:types>=)])
        (if (null? alist-t0/t1)
            (cons (apply type-union t0s)
                  (apply type-union (gen:list-of (random 5) (apply gen:elem-of t1s))))
            (loop (cons (caar alist-t0/t1) t0s)
                  (cons (cdar alist-t0/t1) t1s)
                  (cdr alist-t0/t1)))))))
