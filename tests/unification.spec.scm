#!chezscheme

(import (chezscheme)
        (unification)
        (tests generator)
        (only (utilities) ~~>)
        (dbg))

(assert (equal? (make-var 'a) (make-var 'a)))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))

(define gen:var-identifier-set0 (gen:elem-of (map (~~> (gensym "x")) (iota 20))))
(define gen:var-identifier-set1 (gen:elem-of (map (~~> (gensym "y")) (iota 20))))
(define gen:var-identifier-set2 (gen:elem-of (map (~~> (gensym "z")) (iota 20))))

(define (gen:var-x-set0) (make-var (force gen:var-identifier-set0)))
(define (gen:var-y-set1) (make-var (force gen:var-identifier-set1)))
(define (gen:var-z-set2) (make-var (force gen:var-identifier-set2)))

(define gen:atomic-value
  (gen:one-of
    (lambda () '())
    (lambda () #t)
    (lambda () #f)
    gen:char
    (gen:string 5)
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(random-seed 1234567)

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [v (force gen:atomic-value)])
    (assert (var? x))
    (assert (eq? v (walk v (make-state))))
    (let ([state (make-state)])
      (assert (eq? (unify x x state) state))
      (assert (eq? (unify v v state) state)))
    (let ([state (unify x v (make-state))])
      (assert (equal? (walk x state) v))
      (assert (eq? state (unify x v state)))
      (assert (eq? state (unify v x state))))
    (let ([state (unify v x (make-state))])
      (assert (equal? (walk x state) v))
      (assert (eq? state (unify x v state)))
      (assert (eq? state (unify v x state))))))
