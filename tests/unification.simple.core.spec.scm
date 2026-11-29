#!chezscheme

(import (chezscheme)
        (unification simple core)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(40)))]
          [else (raise e)])
  (walk "hello" 40)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk))
            (assert (equal? (condition-message e) "expected (procedure? ext) but got ~s"))
            (assert (equal? (condition-irritants e) '(#f)))]
          [else (raise e)])
  (walk 99 empty-state #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk))
            (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask ext))"))]
          [else (raise e)])
  (walk #t empty-state even?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(42)))]
          [else (raise e)])
  (unify "hello" 99 42)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify))
            (assert (equal? (condition-message e) "expected (procedure? ext) but got ~s"))
            (assert (equal? (condition-irritants e) '(55)))]
          [else (raise e)])
  (unify "hello" 99 empty-state 55)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify))
            (assert (equal? (condition-message e) "expected (logbit? 4 (procedure-arity-mask ext))"))]
          [else (raise e)])
  (unify "hello" 99 empty-state even?)
  (assert #f))

(assert (var? (make-var 'x)))
(assert (var? (make-var)))

(assert (not (equal? (make-var) (make-var))))

(assert (string=? (format #f "~s" (make-var 'x)) "#[var x]"))

(assert (equal? (make-var 'x) (make-var 'x)))
(assert (not (equal? (make-var 'x) (make-var 'y))))

(assert (= (equal-hash (make-var 'x)) (equal-hash (make-var 'x))))
(assert (not (= (equal-hash (make-var 'x)) (equal-hash (make-var 'y)))))

(assert (equal? (walk (make-var 'x) empty-state)
                (make-var 'x)))

(assert (eq? (unify (make-var 'x) (make-var 'x) empty-state) empty-state))

(let ([s (unify (make-var 'x) 5 empty-state)])
  (assert (= (walk (make-var 'x) s) 5)))

(let ([s (unify 5 (make-var 'x) empty-state)])
  (assert (= (walk (make-var 'x) s) 5)))

(let ([s (unify (cons (make-var 'x) 5) (cons 7 (make-var 'y)) empty-state)])
  (assert (= (walk (make-var 'x) s) 7))
  (assert (= (walk (make-var 'y) s) 5)))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (let ([s (unify (vector x x 2) (vector 3 y 2) empty-state)])
  (assert (= (walk (make-var 'x) s) 3))
  (assert (= (walk (make-var 'y) s) 3))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (assert (not (unify (vector x x 2) (vector 3 y y) empty-state))))
