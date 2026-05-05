#!chezscheme

(import (chezscheme)
        (unification core)
        (hash-set)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'walk))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(99)))]
          [else (raise e)])
  (walk "hello" 99)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unify))
            (assert (equal? (condition-message e) "expected (state? state) or #f but got ~s"))
            (assert (equal? (condition-irritants e) '(louie)))]
          [else (raise e)])
  (unify 'huey 'dewey 'louie)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (hash-set? vars) but got ~s"))
            (assert (equal? (condition-irritants e) '((x y z))))]
          [else (raise e)])
  (imply '(x y z) #f #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (fxpositive? (hash-set-size vars)) but got ~s"))
            (assert (equal? (condition-irritants e) '(0)))]
          [else (raise e)])
  (imply (hash-set) #f #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (var? var) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (imply (hash-set 5) #f #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (procedure? antecedent) but got ~s"))
            (assert (equal? (condition-irritants e) '(55)))]
          [else (raise e)])
  (imply (hash-set (make-var 'x)) 55 #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask antecedent))"))]
          [else (raise e)])
  (imply (hash-set (make-var 'x)) (delay 55) #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (procedure? consequent) but got ~s"))
            (assert (equal? (condition-irritants e) '(79)))]
          [else (raise e)])
  (imply (hash-set (make-var 'x)) (lambda (#:state) #f) 79 #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask consequent))"))]
          [else (raise e)])
  (imply (hash-set (make-var 'x)) (lambda (#:state) #f) (delay 79) #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (state? state) or #f but got ~s"))
            (assert (equal? (condition-irritants e) '(#t)))]
          [else (raise e)])
  (imply (hash-set (make-var 'x)) (lambda (#:state) #f) (lambda (#:state) #f) #t)
  (assert #f))

(assert (equal? (make-var 'a) (make-var 'a)))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))

(define gen:var-identifier-set0 (apply gen:elem-of (map (~~> (gensym "x")) (iota 20))))
(define gen:var-identifier-set1 (apply gen:elem-of (map (~~> (gensym "y")) (iota 20))))
(define gen:var-identifier-set2 (apply gen:elem-of (map (~~> (gensym "z")) (iota 20))))
(define gen:var-identifier-set3 (apply gen:elem-of (map (~~> (gensym "w")) (iota 20))))

(define (gen:var-x-set0) (make-var (force gen:var-identifier-set0)))
(define (gen:var-y-set1) (make-var (force gen:var-identifier-set1)))
(define (gen:var-z-set2) (make-var (force gen:var-identifier-set2)))
(define (gen:var-w-set3) (make-var (force gen:var-identifier-set3)))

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
    (assert (eq? v (walk v initial-state)))
    (assert (eq? (unify x x initial-state) initial-state))
    (assert (eq? (unify v v initial-state) initial-state))
    (let ([state (unify x v initial-state)])
      (assert (equal? (walk x state) v))
      (assert (eq? state (unify x v state)))
      (assert (eq? state (unify v x state))))
    (let ([state (unify v x initial-state)])
      (assert (equal? (walk x state) v))
      (assert (eq? state (unify x v state)))
      (assert (eq? state (unify v x state))))
    (assert (not (unify x x #f)))
    (assert (not (unify x v #f)))
    (assert (not (unify v x #f)))
    (assert (not (unify v v #f)))))

(define (gen:program instructions)
  (let ([gen:instructions (apply gen:shuffle instructions)])
    (lambda ()
      (fold-left
        (lambda (program instruction) (lambda (state) (instruction (program state))))
        (lambda (state) state)
        (force gen:instructions)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [v (force gen:atomic-value)])
    (assert (var? x))
    (assert (var? y))
    (let ([program
            (force
              (gen:one-of
                (gen:program
                  (list (lambda (state) (unify x v state))
                        (lambda (state) (unify v x state))
                        (lambda (state) (unify x y state))
                        (lambda (state) (unify y x state))
                        (lambda (state) (unify y v state))
                        (lambda (state) (unify v y state))))
                (gen:program
                  (list (lambda (state) (unify x v state))
                        (lambda (state) (unify x y state))))))])
      (let* ([old-state initial-state] [new-state (program old-state)])
        (assert (not (equal? new-state old-state)))
        (assert (eq? v (walk x new-state)))
        (assert (eq? v (walk y new-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [v0 (force gen:atomic-value)]
        [v1 (force gen:atomic-value)])
    (let ([program
            (force
              (gen:one-of
                (lambda () (lambda (state) (unify (cons x y) (cons v0 v1) state)))
                (lambda () (lambda (state) (unify (cons v0 v1) (cons x y) state)))
                (lambda () (lambda (state) (unify (cons v0 y) (cons x v1) state)))
                (lambda () (lambda (state) (unify (cons x v1) (cons v0 y) state)))
                (lambda () (lambda (state) (unify (vector x v1) (vector v0 y) state)))
                (gen:program
                  (list (lambda (state) (unify (cons x (cons v1 y)) (cons v0 z) state))
                        (lambda (state) (unify z (cons y v1) state))))))])
      (let* ([old-state initial-state] [new-state (program old-state)])
        (assert (not (equal? new-state old-state)))
        (assert (eq? v0 (walk x new-state)))
        (assert (eq? v1 (walk y new-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)])
    (let-values ([(v0 v1) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:one-of
                  (gen:program
                    (list (lambda (state) (unify x (cons y v0) state))
                          (lambda (state) (unify (cons v0 v1) x state))))
                  (gen:program
                    (list (lambda (state) (unify x (cons v0 y) state))
                          (lambda (state) (unify (cons v1 v0) x state))))
                  (gen:program
                    (list (lambda (state) (unify x (vector y v0) state))
                          (lambda (state) (unify (vector v0 v1) x state))))))])
        (assert (not (program initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x) (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state))
                        (lambda (state) (unify y v0 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) v0))))
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x) (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v1 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v1))
          (assert (eq? (walk y state) v2))))
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x) (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify y v1 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) x))
          (assert (eq? (walk y state) v1)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x y) (~~> (unify x y <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) y)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x y) (~~> (unify x y <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state))
                        (lambda (state) (unify y v2 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) v2)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [w (force gen:var-w-set3)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x y) (~~> (unify x (cons y v2) <>)) (~~> (unify w v0 <>)) state))
                        (lambda (state) (unify x (cons z v2) state))
                        (lambda (state) (unify z v1 state))
                        (lambda (state) (unify y z state)))))])
        (let ([state (program initial-state)])
          (assert (equal? (walk x state) (cons v1 v2)))
          (assert (eq? (walk y state) v1))
          (assert (eq? (walk z state) v1))
          (assert (eq? (walk w state) v0)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [w (force gen:var-w-set3)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (hash-set x) (~~> (unify x v0 <>)) (~~> (unify z v1 <>)) state))
                        (lambda (state) (imply (hash-set z) (~~> (unify z v1 <>)) (~~> (unify w v1 <>)) state))
                        (lambda (state) (unify x y state))
                        (lambda (state) (unify y v0 state)))))])
        (let ([state (program initial-state)])
          (assert (state? state))
          (assert (state? (unify w v1 state)))
          (assert (not (unify w v2 state))))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set0)]
        [y (force gen:var-y-set1)]
        [z (force gen:var-z-set2)]
        [w (force gen:var-w-set3)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state)
                          (imply
                            (hash-set x z)
                            (~~> (imply (hash-set x y) (~~> (unify x y <>)) (~~> (unify z v1 <>)) <>))
                            (~~> (unify w v2 <>))
                            state))
                        (lambda (state) (unify x v0 state))
                        (lambda (state) (unify y v0 state)))))])
        (let ([state (program initial-state)])
          (assert (state? state))
          (assert (equal? (walk x state) v0))
          (assert (equal? (walk y state) v0))
          (assert (equal? (walk z state) z))
          (assert (equal? (walk w state) w))
          (let ([state (unify z v2 state)])
            (assert (equal? (walk z state) v2))
            (assert (equal? (walk w state) w)))
          (let ([state (unify z v1 state)])
            (assert (equal? (walk z state) v1))
            (assert (equal? (walk w state) v2))))))))

(let ([x (make-var 'x)]
      [y (make-var 'y)])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
              (assert (equal? (condition-message e) "probably issue with missing variables in watch set, only got ~s"))
              (assert (equal? (condition-irritants e) (list (list x))))]
            [else (raise e)])
    (~> initial-state
        (unify x 5 <>)
        (imply (hash-set x) (~~> (unify x y <>)) (~~> <>) <>))
    (assert #f)))
