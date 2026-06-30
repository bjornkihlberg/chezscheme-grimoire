#!chezscheme

(import (chezscheme)
        (unification)
        (prefix (unification core) core:)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(random-seed 1234567)

(define-record-type test-record1
  [fields a b c])

(define-record-type test-record2
  [fields x y])

(record-type-equal-procedure (record-type-descriptor test-record1)
  (lambda (a b e?) (and (e? (test-record1-a a) (test-record1-a b))
                        (e? (test-record1-b a) (test-record1-b b))
                        (e? (test-record1-c a) (test-record1-c b)))))

(record-type-equal-procedure (record-type-descriptor test-record2)
  (lambda (a b e?) (and (e? (test-record2-x a) (test-record2-x b))
                        (e? (test-record2-y a) (test-record2-y b)))))

(core:walk-extension
  (lambda (e state)
    (cond [(test-record1? e)
            (make-test-record1
              (core:walk (test-record1-a e) state)
              (core:walk (test-record1-b e) state)
              (core:walk (test-record1-c e) state))]
          [(test-record2? e)
            (make-test-record2
              (core:walk (test-record2-x e) state)
              (core:walk (test-record2-y e) state))]
          [else (core:default-walk-extension e state)])))

(core:unify-extension
  (lambda (x y state)
    (cond [(and (test-record1? x) (test-record1? y))
            (~> state
                (unify (test-record1-a x) (test-record1-a y) <>)
                (unify (test-record1-b x) (test-record1-b y) <>)
                (unify (test-record1-c x) (test-record1-c y) <>))]
          [(and (test-record2? x) (test-record2? y))
            (~> state
                (unify (test-record2-x x) (test-record2-x y) <>)
                (unify (test-record2-y x) (test-record2-y y) <>))]
          [else (core:default-unify-extension x y state)])))

(let ([state
        (unify
          (make-test-record1
            (make-test-record2 1 (core:make-var 'x))
            (core:make-var 'y)
            55)
          (make-test-record1
            (core:make-var 'y)
            (make-test-record2 (core:make-var 'z) 70)
            55)
          core:initial-state)])
  (assert (core:state? state))
  (assert (equal? (core:walk (core:make-var 'x) state) 70))
  (assert (equal? (core:walk (core:make-var 'y) state) (make-test-record2 1 70)))
  (assert (equal? (core:walk (core:make-var 'z) state) 1)))

(let ([state
        (disunify
          (make-test-record2 1 (core:make-var 'x))
          (make-test-record2 (core:make-var 'y) 70)
          core:initial-state)])
  (assert (core:state? state))
  (assert (equal? (core:walk (core:make-var 'x) state) (core:make-var 'x)))
  (assert (equal? (core:walk (core:make-var 'y) state) (core:make-var 'y)))
  (let ([state (unify (core:make-var 'x) 70 state)])
    (assert (core:state? state))
    (assert (not (unify (core:make-var 'y) 1 state))))
  (let ([state (unify (core:make-var 'x) 71 state)])
    (assert (core:state? state))
    (assert (core:state? (unify (core:make-var 'y) 1 state))))
  (let ([state (unify (core:make-var 'y) 1 state)])
    (assert (core:state? state))
    (assert (not (unify (core:make-var 'x) 70 state))))
  (let ([state (unify (core:make-var 'y) 2 state)])
    (assert (core:state? state))
    (assert (core:state? (unify (core:make-var 'x) 70 state)))))

(let ([state
        (disunify
          (make-test-record1
            (make-test-record2 1 (core:make-var 'x))
            (core:make-var 'y)
            55)
          (make-test-record1
            (core:make-var 'y)
            (make-test-record2 (core:make-var 'z) 70)
            55)
          core:initial-state)])
  (assert (core:state? state))
  (assert (equal? (core:walk (core:make-var 'x) state) (core:make-var 'x)))
  (assert (equal? (core:walk (core:make-var 'y) state) (core:make-var 'y)))
  (assert (equal? (core:walk (core:make-var 'z) state) (core:make-var 'z)))
  (let ([state (unify (core:make-var 'x) 70 state)])
    (assert (core:state? state))
    (let ([state (unify (core:make-var 'z) 1 state)])
      (assert (core:state? state))
      (assert (not (unify (core:make-var 'y) (make-test-record2 1 70) state)))
      (assert (core:state? (unify (core:make-var 'y) (make-test-record2 2 70) state)))
      (assert (core:state? (unify (core:make-var 'y) (make-test-record2 1 71) state))))))

(define-record-type char-type
  [parent core:type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define type:char (make-char-type))

(define-record-type string-type
  [parent core:type]
  [protocol (lambda (new)
              (lambda ()
                ((new))))])

(define type:string (make-string-type))

(define-record-type number-type
  [parent core:type]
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

(core:type-unifier
  (lambda (t0 t1)
    (cond [(and (string-type? t0) (string-type? t1)) type:string]
          [(and (char-type? t0) (char-type? t1)) type:char]
          [(and (number-type? t0) (number-type? t1))
            (cond [(not (number-type-exactness t0)) t1]
                  [(not (number-type-exactness t1)) t0]
                  [else (and (eq? (number-type-exactness t0) (number-type-exactness t1)) t0)])]
          [else #f])))

(core:type-predicate
  (lambda (t x)
    (cond [(string-type? t) (string? x)]
          [(char-type? t) (char? x)]
          [(number-type? t)
            (and (number? x)
              (case (number-type-exactness t)
                [#f #t]
                [exact (exact? x)]
                [inexact (inexact? x)]
                [else (assert #f)]))]
          [else (assertion-violationf 'core:type-predicate "unknown type ~s" t)])))

(define gen:var-identifier-set0 (apply gen:elem-of (map (~~> (gensym "x")) (iota 20))))
(define gen:var-identifier-set1 (apply gen:elem-of (map (~~> (gensym "y")) (iota 20))))
(define gen:var-identifier-set2 (apply gen:elem-of (map (~~> (gensym "z")) (iota 20))))
(define gen:var-identifier-set3 (apply gen:elem-of (map (~~> (gensym "w")) (iota 20))))

(define (gen:var-x-set) (core:make-var (force gen:var-identifier-set0)))
(define (gen:var-y-set) (core:make-var (force gen:var-identifier-set1)))
(define (gen:var-z-set) (core:make-var (force gen:var-identifier-set2)))
(define (gen:var-w-set) (core:make-var (force gen:var-identifier-set3)))

(define gen:atomic-value
  (gen:one-of
    (lambda () '())
    (lambda () #t)
    (lambda () #f)
    gen:char
    (gen:string 5)
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(define (gen:program instructions)
  (let ([gen:instructions (apply gen:shuffle instructions)])
    (lambda ()
      (fold-left
        (lambda (program instruction) (lambda (state) (instruction (program state))))
        (lambda (state) state)
        (force gen:instructions)))))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'disunify))
            (assert (equal? (condition-message e) "expected (state? state) or #f but got ~s"))
            (assert (equal? (condition-irritants e) '(louie)))]
          [else (raise e)])
  (disunify 'huey 'dewey 'louie)
  (assert #f))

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
                            (lambda () (lambda (state) (disunify x x state)))
                            (lambda () (lambda (state) (disunify x y state)))
                            (lambda () (lambda (state) (disunify x z state)))
                            (lambda () (lambda (state) (disunify x w state))))))))])
        (assert (not (program core:initial-state))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t0 t1)
                    ((gen:one-of
                      (lambda () (values type:char type:string))
                      (lambda () (values type:char type:number))
                      (lambda () (values type:number type:number))
                      (lambda () (values type:number type:integer))
                      (lambda () (values type:number type:float))
                      (lambda () (values type:integer type:float))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x t0 state)))
                            (lambda () (lambda (state) (core:type-of y t0 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of z t1 state)))
                            (lambda () (lambda (state) (core:type-of w t1 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (disunify x z state)))
                            (lambda () (lambda (state) (disunify x w state)))
                            (lambda () (lambda (state) (disunify y z state)))
                            (lambda () (lambda (state) (disunify y w state))))))))])
        (assert (core:state? (program core:initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t0 t1)
                    ((gen:one-of
                      (lambda () (values type:string type:string))
                      (lambda () (values type:char type:char))
                      (lambda () (values type:number type:number))
                      (lambda () (values type:integer type:integer))
                      (lambda () (values type:float type:float))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of x t0 state)))
                            (lambda () (lambda (state) (core:type-of y t0 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (core:type-of z t1 state)))
                            (lambda () (lambda (state) (core:type-of w t1 state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (disunify x z state)))
                            (lambda () (lambda (state) (disunify x w state)))
                            (lambda () (lambda (state) (disunify y z state)))
                            (lambda () (lambda (state) (disunify y w state))))))))])
        (assert (core:state? (program core:initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t0 t1)
                    ((gen:one-of
                      (lambda () (values type:string type:string))
                      (lambda () (values type:char type:char))
                      (lambda () (values type:number type:number))
                      (lambda () (values type:integer type:integer))
                      (lambda () (values type:float type:float))))])
      (let ([program
              (force
                (gen:program
                  (list (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify y x state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify z w state)))
                            (lambda () (lambda (state) (unify w z state)))))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (disunify (cons x z) (cons y w) state)))
                            (lambda () (lambda (state) (disunify (cons z x) (cons w y) state))))))))])
        (assert (not (program core:initial-state)))))))

(do ([i 0 (fx1+ i)])
    ((fx>= i 100))
  (let ([x (force gen:var-x-set)]
        [y (force gen:var-y-set)]
        [z (force gen:var-z-set)]
        [w (force gen:var-w-set)])
    (let-values ([(t0 t1)
                    ((gen:one-of
                      (lambda () (values type:string type:string))
                      (lambda () (values type:char type:char))
                      (lambda () (values type:number type:number))
                      (lambda () (values type:integer type:integer))
                      (lambda () (values type:float type:float))))])
      (let ([program
              (force
                (gen:program
                  (list (lambda (state) (disunify (cons x z) (cons y w) state))
                        (force
                          (gen:one-of
                            (lambda () (lambda (state) (unify x z state)))
                            (lambda () (lambda (state) (unify y w state)))
                            (lambda () (lambda (state) (unify x y state)))
                            (lambda () (lambda (state) (unify z w state))))))))])
        (assert (core:state? (program core:initial-state)))))))
