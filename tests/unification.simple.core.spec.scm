#!chezscheme

(import (chezscheme)
        (unification simple core))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'ground?-extension))
            (assert (equal? (condition-message e) "expected (procedure? ground?-extension) but got ~s"))
            (assert (equal? (condition-irritants e) '(stuff)))]
          [else (raise e)])
  (ground?-extension 'stuff)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'ground?-extension))
         0   (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask ground?-extension))"))]
          [else (raise e)])
  (ground?-extension (lambda (#:a) 'a))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk-extension))
            (assert (equal? (condition-message e) "expected (procedure? walk-extension) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (walk-extension "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk-extension))
         0   (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask walk-extension))"))]
          [else (raise e)])
  (walk-extension (lambda () 1337))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify-extension))
            (assert (equal? (condition-message e) "expected (procedure? unify-extension) but got ~s"))
            (assert (equal? (condition-irritants e) '(#f)))]
          [else (raise e)])
  (unify-extension #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify-extension))
         0   (assert (equal? (condition-message e) "expected (logbit? 4 (procedure-arity-mask unify-extension))"))]
          [else (raise e)])
  (unify-extension (lambda (x #:y) x))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(40)))]
          [else (raise e)])
  (walk "hello" 40)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(42)))]
          [else (raise e)])
  (unify "hello" 99 42)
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

(assert (not (ground? (make-var 'x))))
(assert (ground? 'x))
(assert (ground? '(x . y)))
(assert (ground? '(x y z a b c)))
(assert (not (ground? `(x y z (a b (s t ,(make-var 'u) v) c) w))))
(assert (not (ground? `(x y z #(a b (s t ,(make-var 'u) v) c) w))))
(assert (ground? '(x y z #(a b (s t u v) c) w)))
