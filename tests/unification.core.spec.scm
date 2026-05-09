#!chezscheme

(import (chezscheme)
        (unification core)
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
            (assert (equal? (condition-message e) "expected (procedure? antecedent) but got ~s"))
            (assert (equal? (condition-irritants e) '(55)))]
          [else (raise e)])
  (imply 55 #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask antecedent))"))]
          [else (raise e)])
  (imply (delay 55) #f #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (procedure? consequent) but got ~s"))
            (assert (equal? (condition-irritants e) '(79)))]
          [else (raise e)])
  (imply (lambda (#:state) #f) 79 #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask consequent))"))]
          [else (raise e)])
  (imply (lambda (#:state) #f) (delay 79) #f)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'imply))
            (assert (equal? (condition-message e) "expected (state? state) or #f but got ~s"))
            (assert (equal? (condition-irritants e) '(#t)))]
          [else (raise e)])
  (imply (lambda (#:state) #f) (lambda (#:state) #f) #t)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-of))
            (assert (equal? (condition-message e) "expected (type? t) but got ~s"))
            (assert (equal? (condition-irritants e) (list (make-var 'x))))]
          [else (raise e)])
  (type-of 5 (make-var 'x) #f)
  (assert #f))

(define-record-type char-type
  [parent type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define type:char (make-char-type))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-of))
            (assert (equal? (condition-message e) "expected (state? state) or #f but got ~s"))
            (assert (equal? (condition-irritants e) '(117)))]
          [else (raise e)])
  (type-of 5 type:char 117)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-unifier))
            (assert (equal? (condition-message e) "expected (procedure? type-unifier) but got ~s"))
            (assert (equal? (condition-irritants e) '(char)))]
          [else (raise e)])
  (type-unifier 'char)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-unifier))
            (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask type-unifier))"))]
          [else (raise e)])
  (type-unifier char?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-predicate))
            (assert (equal? (condition-message e) "expected (procedure? type-predicate) but got ~s"))
            (assert (equal? (condition-irritants e) '(char)))]
          [else (raise e)])
  (type-predicate 'char)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'type-predicate))
            (assert (equal? (condition-message e) "expected (logbit? 3 (procedure-arity-mask type-predicate))"))]
          [else (raise e)])
  (type-predicate char?)
  (assert #f))

(assert (equal? (make-var 'a) (make-var 'a)))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))

(define gen:var-identifier-set0 (apply gen:elem-of (map (~~> (gensym "x")) (iota 20))))
(define gen:var-identifier-set1 (apply gen:elem-of (map (~~> (gensym "y")) (iota 20))))
(define gen:var-identifier-set2 (apply gen:elem-of (map (~~> (gensym "z")) (iota 20))))
(define gen:var-identifier-set3 (apply gen:elem-of (map (~~> (gensym "w")) (iota 20))))

(define (gen:var-x-set) (make-var (force gen:var-identifier-set0)))
(define (gen:var-y-set) (make-var (force gen:var-identifier-set1)))
(define (gen:var-z-set) (make-var (force gen:var-identifier-set2)))
(define (gen:var-w-set) (make-var (force gen:var-identifier-set3)))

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
  (let ([x (force gen:var-x-set)]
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
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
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
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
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
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)])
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
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state))
                        (lambda (state) (unify y v0 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) v0))))
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v1 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v1))
          (assert (eq? (walk y state) v2))))
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x v1 <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify y v1 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) x))
          (assert (eq? (walk y state) v1)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x y <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) y)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x y <>)) (~~> (unify y v2 <>)) state))
                        (lambda (state) (unify x v2 state))
                        (lambda (state) (unify y v2 state)))))])
        (let ([state (program initial-state)])
          (assert (eq? (walk x state) v2))
          (assert (eq? (walk y state) v2)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x (cons y v2) <>)) (~~> (unify w v0 <>)) state))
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
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (imply (~~> (unify x v0 <>)) (~~> (unify z v1 <>)) state))
                        (lambda (state) (imply (~~> (unify z v1 <>)) (~~> (unify w v1 <>)) state))
                        (lambda (state) (unify x y state))
                        (lambda (state) (unify y v0 state)))))])
        (let ([state (program initial-state)])
          (assert (state? state))
          (assert (state? (unify w v1 state)))
          (assert (not (unify w v2 state))))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:atomic-value)])
    (let-values ([(v1 v2) (apply values (force (gen:list-of-unique 2 gen:atomic-value)))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state)
                          (imply
                            (~~> (imply (~~> (unify x y <>)) (~~> (unify z v1 <>)) <>))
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

(define-record-type string-type
  [parent type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define type:string (make-string-type))

(let ([f (type-unifier)])
  (type-unifier
    (lambda (t0 t1)
      (if (and (string-type? t0) (string-type? t1))
          type:string
          (f t0 t1)))))

(let ([f (type-unifier)])
  (type-unifier
    (lambda (t0 t1)
      (if (and (char-type? t0) (char-type? t1))
          type:char
          (f t0 t1)))))

(let ([f (type-predicate)])
  (type-predicate
    (lambda (t x state)
      (if (char-type? t)
          (and (char? x) state)
          (f t x state)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v (force (gen:fixnum -1000 1000))])
    (let ([program
            (force
              (gen:program
                (list (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify y z state)))
                          (lambda () (lambda (state) (unify z y state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z w state)))
                          (lambda () (lambda (state) (unify w z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x v state)))
                          (lambda () (lambda (state) (unify y v state)))
                          (lambda () (lambda (state) (unify z v state)))
                          (lambda () (lambda (state) (unify w v state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:string state)))
                          (lambda () (lambda (state) (type-of y type:string state)))
                          (lambda () (lambda (state) (type-of z type:string state)))
                          (lambda () (lambda (state) (type-of w type:string state))))))))])
      (assert (not (program initial-state))))))

(let ([f (type-predicate)])
  (type-predicate
    (lambda (t x state)
      (if (string-type? t)
          (and (string? x) state)
          (f t x state)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v (force (gen:string 5))])
    (let ([program
            (force
              (gen:program
                (list (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x v state)))
                          (lambda () (lambda (state) (unify v x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z y state)))
                          (lambda () (lambda (state) (unify y z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z w state)))
                          (lambda () (lambda (state) (unify w z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) (type-of w type:char state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) (type-of w type:char state)))
                          (lambda () (lambda (state) (type-of x type:string state)))
                          (lambda () (lambda (state) (type-of y type:string state)))
                          (lambda () (lambda (state) (type-of z type:string state)))
                          (lambda () (lambda (state) (type-of w type:string state))))))))])
      (assert (not (program initial-state))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v (force gen:char)])
    (let ([program
            (force
              (gen:program
                (list (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x v state)))
                          (lambda () (lambda (state) (unify v x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z y state)))
                          (lambda () (lambda (state) (unify y z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z w state)))
                          (lambda () (lambda (state) (unify w z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) (type-of w type:char state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) (type-of w type:char state))))))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (eq? (walk x state) v))
        (assert (eq? (walk y state) v))
        (assert (eq? (walk z state) v))
        (assert (eq? (walk w state) v))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force (gen:fixnum 0 10))]
        [v1 (force (gen:flonum 0.0 1.0))])
    (let ([program
            (force
              (gen:program
                (list (lambda (state) (imply (~~> (type-of x type:char <>)) (~~> (unify w v0 <>)) state))
                      (lambda (state) (imply (~~> (type-of x type:string <>)) (~~> (unify w v1 <>)) state))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z y state)))
                          (lambda () (lambda (state) (unify y z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) state)))))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (var? (walk x state)))
        (assert (var? (walk y state)))
        (assert (var? (walk z state)))
        (assert (eq? (walk w state) v0))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:char)]
        [v1 (force (gen:string 5))])
    (let ([program
            (force
              (gen:program
                (list (lambda (state)
                        (imply
                          (lambda (state) (type-of x type:char state))
                          (lambda (state) (unify w v1 state))
                          state))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z y state)))
                          (lambda () (lambda (state) (unify y z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x v0 state)))
                          (lambda () (lambda (state) (unify y v0 state)))
                          (lambda () (lambda (state) (unify z v0 state))))))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (eq? (walk x state) v0))
        (assert (eq? (walk y state) v0))
        (assert (eq? (walk z state) v0))
        (assert (eq? (walk w state) v1))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let ([program
            (force
              (gen:program
                (list (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify x y state)))
                          (lambda () (lambda (state) (unify y x state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify y z state)))
                          (lambda () (lambda (state) (unify z y state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (unify z w state)))
                          (lambda () (lambda (state) (unify w z state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:char state)))
                          (lambda () (lambda (state) (type-of y type:char state)))
                          (lambda () (lambda (state) (type-of z type:char state)))
                          (lambda () (lambda (state) (type-of w type:char state)))))
                      (force
                        (gen:one-of
                          (lambda () (lambda (state) (type-of x type:string state)))
                          (lambda () (lambda (state) (type-of y type:string state)))
                          (lambda () (lambda (state) (type-of z type:string state)))
                          (lambda () (lambda (state) (type-of w type:string state))))))))])
      (assert (not (program initial-state))))))

(define-record-type my-record
  [fields x y])

(set-record-type-walk-method! (record-type-descriptor my-record)
  (lambda (r walk)
    (make-my-record
      (walk (my-record-x r))
      (walk (my-record-y r)))))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-walk-method!))
            (assert (equal? (condition-message e) "expected (record-type-descriptor? rtd) but got ~s"))
            (assert (equal? (condition-irritants e) '(char)))]
          [else (raise e)])
  (set-record-type-walk-method! 'char "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-walk-method!))
            (assert (equal? (condition-message e) "expected (procedure? walk-method) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (set-record-type-walk-method! (record-type-descriptor my-record) "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-walk-method!))
            (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask walk-method))"))]
          [else (raise e)])
  (set-record-type-walk-method! (record-type-descriptor my-record) char?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-walk-method!))
            (assert (equal? (condition-message e) "walk method for rtd ~s is already set"))
            (assert (equal? (condition-irritants e) (list (record-type-descriptor my-record))))]
          [else (raise e)])
  (set-record-type-walk-method! (record-type-descriptor my-record) equal?)
  (assert #f))

(set-record-type-unify-method!
  (record-type-descriptor my-record)
  (record-type-descriptor my-record)
  (lambda (a b state unify)
    (~> state
        (unify (my-record-x a) (my-record-x b) <>)
        (unify (my-record-y a) (my-record-y b) <>))))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-unify-method!))
            (assert (equal? (condition-message e) "expected (record-type-descriptor? t0-rtd) but got ~s"))
            (assert (equal? (condition-irritants e) '(char)))]
          [else (raise e)])
  (set-record-type-unify-method! 'char 'string "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-unify-method!))
            (assert (equal? (condition-message e) "expected (record-type-descriptor? t1-rtd) but got ~s"))
            (assert (equal? (condition-irritants e) '(string)))]
          [else (raise e)])
  (set-record-type-unify-method! (record-type-descriptor my-record) 'string "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-unify-method!))
            (assert (equal? (condition-message e) "expected (procedure? unify-method) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (set-record-type-unify-method! (record-type-descriptor my-record) (record-type-descriptor my-record) "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-unify-method!))
            (assert (equal? (condition-message e) "expected (logbit? 4 (procedure-arity-mask unify-method))"))]
          [else (raise e)])
  (set-record-type-unify-method! (record-type-descriptor my-record) (record-type-descriptor my-record) char?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'set-record-type-unify-method!))
            (assert (equal? (condition-message e) "unify method for (~s ~s) is already set"))
            (assert (equal? (condition-irritants e) (list (record-type-descriptor my-record) (record-type-descriptor my-record))))]
          [else (raise e)])
  (set-record-type-unify-method! (record-type-descriptor my-record) (record-type-descriptor my-record) (lambda (#:_ #:_ #:_ #:_) #f))
  (assert #f))

(do ([i 0 (fx1+ i)])
    ((fx>= i 10))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [v0 (force gen:char)]
        [v1 (force (gen:string 5))])
    (let ([state
            (unify
              (make-my-record x v1)
              (make-my-record v0 y)
              initial-state)])
      (assert (eq? (walk x state) v0))
      (assert (eq? (walk y state) v1)))))

(define-record-type number-type
  [parent type]
  [fields exactness]
  [protocol (lambda (new)
              (rec make
                (case-lambda
                  [() (make #f)]
                  [(exactness)
                    (meta-cond [(fx= (debug-level) 3) (assert (memq exactness '(#f exact inexact)))])
                    ((new) exactness)])))])

(define type:number (make-number-type))
(define type:integer (make-number-type 'exact))
(define type:float (make-number-type 'inexact))

(let ([f (type-unifier)])
  (type-unifier
    (lambda (t0 t1)
      (if (and (number-type? t0) (number-type? t1))
          (cond [(not (number-type-exactness t0)) t1]
                [(not (number-type-exactness t1)) t0]
                [else (and (eq? (number-type-exactness t0) (number-type-exactness t1)) t0)])
          (f t0 t1)))))

(let ([f (type-predicate)])
  (type-predicate
    (lambda (t x state)
      (if (number-type? t)
          (and (number? x)
            (case (number-type-exactness t)
              [#f state]
              [exact (and (exact? x) state)]
              [inexact (and (inexact? x) state)]
              [else (assert #f)]))
          (f t x state)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t v)
                    ((gen:one-of
                      (lambda () (values type:integer (force (gen:fixnum -1000 1000))))
                      (lambda () (values type:float (force (gen:flonum -1000.0 1000.0))))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify y z state)))
                            (lambda () (lambda (state) (unify z y state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x v state)))
                            (lambda () (lambda (state) (unify y v state)))
                            (lambda () (lambda (state) (unify z v state)))
                            (lambda () (lambda (state) (unify w v state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x t state)))
                            (lambda () (lambda (state) (type-of y t state)))
                            (lambda () (lambda (state) (type-of z t state)))
                            (lambda () (lambda (state) (type-of w t state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x type:number state)))
                            (lambda () (lambda (state) (type-of y type:number state)))
                            (lambda () (lambda (state) (type-of z type:number state)))
                            (lambda () (lambda (state) (type-of w type:number state)))
                            (lambda () (lambda (state) (type-of x t state)))
                            (lambda () (lambda (state) (type-of y t state)))
                            (lambda () (lambda (state) (type-of z t state)))
                            (lambda () (lambda (state) (type-of w t state))))))))])
        (let ([state (program initial-state)])
          (assert (state? state))
          (assert (equal? (walk x state) v))
          (assert (equal? (walk y state) v))
          (assert (equal? (walk z state) v))
          (assert (equal? (walk w state) v)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t v)
                    ((gen:one-of
                      (lambda () (values type:integer (force (gen:flonum -1000.0 1000.0))))
                      (lambda () (values type:float (force (gen:fixnum -1000 1000))))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify y z state)))
                            (lambda () (lambda (state) (unify z y state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x v state)))
                            (lambda () (lambda (state) (unify y v state)))
                            (lambda () (lambda (state) (unify z v state)))
                            (lambda () (lambda (state) (unify w v state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x t state)))
                            (lambda () (lambda (state) (type-of y t state)))
                            (lambda () (lambda (state) (type-of z t state)))
                            (lambda () (lambda (state) (type-of w t state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x type:number state)))
                            (lambda () (lambda (state) (type-of y type:number state)))
                            (lambda () (lambda (state) (type-of z type:number state)))
                            (lambda () (lambda (state) (type-of w type:number state)))
                            (lambda () (lambda (state) (type-of x t state)))
                            (lambda () (lambda (state) (type-of y t state)))
                            (lambda () (lambda (state) (type-of z t state)))
                            (lambda () (lambda (state) (type-of w t state))))))))])
        (assert (not (program initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t0 t1 v)
                    ((gen:one-of
                      (lambda () (values type:integer type:float (force (gen:flonum -1000.0 1000.0))))
                      (lambda () (values type:float type:integer (force (gen:fixnum -1000 1000))))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify y z state)))
                            (lambda () (lambda (state) (unify z y state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x v state)))
                            (lambda () (lambda (state) (unify y v state)))
                            (lambda () (lambda (state) (unify z v state)))
                            (lambda () (lambda (state) (unify w v state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x t1 state)))
                            (lambda () (lambda (state) (type-of y t1 state)))
                            (lambda () (lambda (state) (type-of z t1 state)))
                            (lambda () (lambda (state) (type-of w t1 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x t0 state)))
                            (lambda () (lambda (state) (type-of y t0 state)))
                            (lambda () (lambda (state) (type-of z t0 state)))
                            (lambda () (lambda (state) (type-of w t0 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x type:number state)))
                            (lambda () (lambda (state) (type-of y type:number state)))
                            (lambda () (lambda (state) (type-of z type:number state)))
                            (lambda () (lambda (state) (type-of w type:number state)))
                            (lambda () (lambda (state) (type-of x t0 state)))
                            (lambda () (lambda (state) (type-of y t0 state)))
                            (lambda () (lambda (state) (type-of z t0 state)))
                            (lambda () (lambda (state) (type-of w t0 state))))))))])
        (assert (not (program initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v1 (force gen:atomic-value)])
    (let-values ([(t v0)
                    ((gen:one-of
                      (lambda () (values type:integer (force (gen:fixnum -1000 1000))))
                      (lambda () (values type:float (force (gen:flonum -1000.0 1000.0))))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (imply (~~> (type-of x t <>)) (~~> (unify w v1 <>)) state)))
                            (lambda () (lambda (state) (imply (~~> (type-of y t <>)) (~~> (unify w v1 <>)) state)))
                            (lambda () (lambda (state) (imply (~~> (type-of z t <>)) (~~> (unify w v1 <>)) state)))
                            (lambda () (lambda (state) (imply (~~> (type-of x type:number <>)) (~~> (unify w v1 <>)) state)))
                            (lambda () (lambda (state) (imply (~~> (type-of y type:number <>)) (~~> (unify w v1 <>)) state)))
                            (lambda () (lambda (state) (imply (~~> (type-of z type:number <>)) (~~> (unify w v1 <>)) state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify y z state)))
                            (lambda () (lambda (state) (unify z y state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x v0 state)))
                            (lambda () (lambda (state) (unify y v0 state)))
                            (lambda () (lambda (state) (unify z v0 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x t state)))
                            (lambda () (lambda (state) (type-of y t state)))
                            (lambda () (lambda (state) (type-of z t state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (type-of x type:number state)))
                            (lambda () (lambda (state) (type-of y type:number state)))
                            (lambda () (lambda (state) (type-of z type:number state))))))))])
        (let ([state (program initial-state)])
          (assert (state? state))
          (assert (eq? (walk x state) v0))
          (assert (eq? (walk y state) v0))
          (assert (eq? (walk z state) v0))
          (assert (eq? (walk w state) v1)))))))

(define-record-type list-type
  [parent type]
  [fields of]
  [protocol (lambda (new)
              (rec make
                (case-lambda
                  [() (make #f)]
                  [(of)
                    (meta-cond [(fx= (debug-level) 3) (when of (assert (type? of)))])
                    ((new) of)])))])

(let ([f (type-unifier)])
  (type-unifier
    (lambda (t0 t1)
      (if (and (list-type? t0) (list-type? t1))
          (cond [(not (list-type-of t0)) t1]
                [(not (list-type-of t1)) t0]
                [else (make-list-type (f (list-type-of t0) (list-type-of t1)))])
          (f t0 t1)))))

(let ([f (type-predicate)])
  (type-predicate
    (lambda (t x state)
      (if (list-type? t)
          (cond [(null? x) state]
                [(pair? x)
                  (if (list-type-of t)
                      (type-of (cdr x) t (type-of (car x) (list-type-of t) state))
                      (type-of (cdr x) t state))])
          (f t x state)))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:atomic-value)]
        [v1 (force gen:atomic-value)])
    (let ([program
            (force
              (gen:program
                (list (lambda (state) (unify x (cons y z) state))
                      (lambda (state) (type-of x (make-list-type) state))
                      (lambda (state) (unify z (cons v0 w) state))
                      (lambda (state) (unify w '() state))
                      (lambda (state) (unify y v1 state)))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (equal? (walk x state)
                        (list v1 v0)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force gen:atomic-value)]
        [v1 (force gen:atomic-value)])
    (let ([program
            (force
              (gen:program
                (list (lambda (state) (unify x (cons y z) state))
                      (lambda (state) (type-of x (make-list-type) state))
                      (lambda (state) (unify z (cons v0 w) state))
                      (lambda (state) (unify y v1 state)))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (equal? (walk x state)
                        (cons* v1 v0 w)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)]
        [v0 (force (gen:fixnum -1000 1000))]
        [v1 (force (gen:fixnum -1000 1000))])
    (let ([program
            (force
              (gen:program
                (list (lambda (state) (unify x (cons y z) state))
                      (lambda (state) (type-of x (make-list-type type:integer) state))
                      (lambda (state) (unify z (cons v0 w) state))
                      (lambda (state) (unify w '() state))
                      (lambda (state) (unify y v1 state)))))])
      (let ([state (program initial-state)])
        (assert (state? state))
        (assert (equal? (walk x state)
                        (list v1 v0)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(v0 v1 v2)
                    ((gen:one-of
                      (lambda ()
                        (values (force (gen:fixnum -1000 1000))
                                (force (gen:flonum -1000.0 1000.0))
                                '()))
                      (lambda ()
                        (values (force (gen:flonum -1000.0 1000.0))
                                (force (gen:fixnum -1000 1000))
                                '()))
                      (lambda ()
                        (values (force (gen:flonum -1000.0 1000.0))
                                (force (gen:flonum -1000.0 1000.0))
                                (append (force (gen:list-of (random 5) (gen:flonum -1000.0 1000.0)))
                                        (list (force (gen:fixnum -1000 1000)))
                                        (force (gen:list-of (random 5) (gen:flonum -1000.0 1000.0))))))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (unify x (cons y z) state))
                        (lambda (state) (type-of x (make-list-type type:float) state))
                        (lambda (state) (unify z (cons v0 w) state))
                        (lambda (state) (if v2 (unify w v2 state) state))
                        (lambda (state) (unify y v1 state)))))])
        (assert (not (program initial-state)))))))
