#!chezscheme

(import (chezscheme)
        (unification simple core)
        (hash-set)
        (only (utilities) ~>))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'current-fact-checker))
            (assert (equal? (condition-message e) "expected (procedure? current-fact-checker) but got ~s"))
            (assert (equal? (condition-irritants e) '(0)))]
          [else (raise e)])
  (current-fact-checker 0)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'current-fact-checker))
            (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask current-fact-checker))"))]
          [else (raise e)])
  (current-fact-checker eq?)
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

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'in))
            (assert (equal? (condition-message e) "expected (var? var) but got ~s"))
            (assert (equal? (condition-irritants e) (list (cons 'a (make-var 'x)))))]
          [else (raise e)])
  (in (cons 'a (make-var 'x)) (hash-set 'a 'b) 22)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'in))
            (assert (equal? (condition-message e) "expected (hash-set? domain) but got ~s"))
            (assert (equal? (condition-irritants e) '(#())))]
          [else (raise e)])
  (in (make-var 'a) '#() 'yo)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'in))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(yo)))]
          [else (raise e)])
  (in (make-var 'a) (hash-set 1 2 3) 'yo)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'in))
            (assert (equal? (condition-message e) "expected (and (not (pair? element)) (not (var? element))) but got ~s"))
            (assert (equal? (condition-irritants e) '((1 . 4))))]
          [else (raise e)])
  (in (make-var 'a) (hash-set (cons 1 4) 2 3) 'yo)
  (assert #f))

(assert (var? (make-var 'x)))

(assert (string=? (format #f "~s" (make-var 'x)) "#[var x]"))

(assert (equal? (make-var 'x) (make-var 'x)))
(assert (not (equal? (make-var 'x) (make-var 'y))))

(assert (= (equal-hash (make-var 'x)) (equal-hash (make-var 'x))))
(assert (not (= (equal-hash (make-var 'x)) (equal-hash (make-var 'y)))))

(assert (equal? (walk (make-var 'x) empty-state)
                (make-var 'x)))

(assert (not (unify 'a 'b empty-state)))
(assert (eq? (unify 'a 'a empty-state) empty-state))

(assert (eq? (unify (make-var 'x) (make-var 'x) empty-state) empty-state))

(let ([s (unify (make-var 'x) 5 empty-state)])
  (assert (= (walk (make-var 'x) s) 5)))

(let ([s (unify 5 (make-var 'x) empty-state)])
  (assert (= (walk (make-var 'x) s) 5)))

(let ([s (unify (cons (make-var 'x) 5) (cons 7 (make-var 'y)) empty-state)])
  (assert (= (walk (make-var 'x) s) 7))
  (assert (= (walk (make-var 'y) s) 5)))

(assert (not (in (make-var 'x) (hash-set) empty-state)))

(let ([s (in (make-var 'x) (hash-set 'a) empty-state)])
  (assert (equal? (walk (make-var 'x) s) 'a)))

(let ([s (in (make-var 'x) (hash-set 'a 'b 'c) empty-state)])
  (assert (equal? (walk (make-var 'x) s) (make-var 'x))))

(let ([s (in (make-var 'x) (hash-set 'a 'b 'c) empty-state)])
  (assert (equal? (walk (make-var 'x) s) (make-var 'x))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b) <>)
      (in y (hash-set 'b 'c) <>)
      (unify x y <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b) <>)
      (in y (hash-set 'b 'c) <>)
      (unify y x <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b) <>)
      (unify x y <>)
      (in y (hash-set 'b 'c) <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (unify x y <>)
      (in x (hash-set 'a 'b) <>)
      (in y (hash-set 'b 'c) <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(let ([x (make-var 'x)])
  (~> empty-state
      (in x (hash-set 'a 'b 'c) <>)
      (unify x 'c <>)
      (assert (equal? (walk x <>) 'c))))

(let ([x (make-var 'x)])
  (~> empty-state
      (in x (hash-set 'a 'b 'c) <>)
      (unify 'c x <>)
      (assert (equal? (walk x <>) 'c))))

(let ([x (make-var 'x)])
  (~> empty-state
      (unify x 'c <>)
      (in x (hash-set 'a 'b 'c) <>)
      (assert (equal? (walk x <>) 'c))))

(let ([x (make-var 'x)])
  (~> empty-state
      (in x (hash-set 'a 'b) <>)
      (unify x 'c <>)
      (assert (not <>))))

(let ([x (make-var 'x)])
  (~> empty-state
      (in x (hash-set 'a 'd 'e) <>)
      (in x (hash-set 'a 'b 'c 'd) <>)
      (unify 'c x <>)
      (assert (not <>))))

(let ([x (make-var 'x)])
  (~> empty-state
      (unify x 'c <>)
      (in x (hash-set 'a 'b) <>)
      (assert (not <>))))

(let ([x (make-var 'x)])
  (~> empty-state
      (unify x '(a . b) <>)
      (in x (hash-set 'a 'b) <>)
      (assert (not <>))))

(let ([x (make-var 'x)])
  (~> empty-state
      (in x (hash-set 'a 'b 'c) <>)
      (in x (hash-set 'd 'e) <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b 'c) <>)
      (in y (hash-set 'u 'v 'w) <>)
      (unify x y <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b 'c) <>)
      (in y (hash-set 'b 'c 'd) <>)
      (unify x y <>)
      (unify y 'b <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (in x (hash-set 'a 'b) <>)
      (in y (hash-set 'b 'c 'd) <>)
      (unify x y <>)
      (begin
        (assert (equal? (walk x <>) 'b))
        (assert (equal? (walk y <>) 'b)))))

(assert (ground? 123))
(assert (ground? '(1 (2 3 (4) ()) 5)))
(assert (not (ground? (make-var 'x))))
(assert (not (ground? `(1 (2 3 (4) (,(make-var 'x))) 5))))

(let ([x (make-var 'x)])
  (~> empty-state
      (assume `(nice? ,x) #t <>)
      (assert (eq? (walk x <>) x))))

(let ([x (make-var 'x)])
  (~> empty-state
      (assume `(nice? ,x) #f <>)
      (assert (eq? (walk x <>) x))))

(let ([x (make-var 'x)])
  (~> empty-state
      (assume `(nice? ,x) #t <>)
      (assume `(nice? ,x) #f <>)
      (assert (not <>))))

(let ([x (make-var 'x)])
  (let*  ([s0 (assume `(nice? ,x) #t empty-state)]
          [s1 (assume `(nice? ,x) #t s0)])
    (assert (eq? s0 s1))))

(let ([x (make-var 'x)])
  (let*  ([s0 (assume `(nice? ,x) #f empty-state)]
          [s1 (assume `(nice? ,x) #f s0)])
    (assert (eq? s0 s1))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (~> empty-state
      (assume `(nice? ,x) #t <>)
      (assume `(nice? ,y) #f <>)
      (begin
        (assert (eq? (walk x <>) x))
        (assert (eq? (walk y <>) y)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (unify y x <>)
      (unify y z <>)
      (assume `(nice? ,x) #t <>)
      (assume `(nice? ,z) #f <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (unify y x <>)
      (assume `(nice? ,x) #t <>)
      (unify y z <>)
      (assume `(nice? ,z) #f <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (assume `(nice? ,x) #t <>)
      (unify y x <>)
      (unify y z <>)
      (assume `(nice? ,z) #f <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (assume `(nice? ,x) #t <>)
      (unify y x <>)
      (assume `(nice? ,z) #f <>)
      (unify y z <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (unify y x <>)
      (assume `(nice? ,z) #f <>)
      (assume `(nice? ,x) #t <>)
      (unify y z <>)
      (assert (not <>))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)])
  (~> empty-state
      (assume `(nice? ,z) #f <>)
      (unify y x <>)
      (unify y z <>)
      (assume `(nice? ,x) #t <>)
      (assert (not <>))))
