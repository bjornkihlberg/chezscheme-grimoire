#!chezscheme

(import (chezscheme)
        (unification)
        (dbg))

(assert (not (equal? (make-var 'a) (make-var 'a))))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))
(assert (string=? (format "~s" (make-var #f)) "#<var>"))
(assert (string=? (format "~s" (make-var)) "#<var>"))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [state (make-state)])
  (assert (equal? 666 (walk 666 state)))
  (assert (equal? x (walk x state)))
  (assert (equal? y (walk y state)))
  (let ([state (extend-substitutions x y state)])
    (assert (state? state))
    (assert (equal? (walk x state) y)))
  (let ([state (extend-substitutions x 4 (extend-substitutions y 3 state))])
    (assert (state? state))
    (assert (equal? (walk x state) 4))
    (assert (equal? (walk y state) 3)))
  (let ([state (extend-substitutions y 2 (extend-substitutions x y state))])
    (assert (state? state))
    (assert (equal? (walk x state) 2))
    (assert (equal? (walk y state) 2)))
  (let ([state (extend-substitutions x (cons y y) (extend-substitutions y 7 state))])
    (assert (state? state))
    (assert (equal? (walk x state) (cons 7 7)))
    (assert (equal? (walk y state) 7)))
  (let ([state (extend-substitutions x (cons y (vector y y 5)) (extend-substitutions y 7 state))])
    (assert (state? state))
    (assert (equal? (walk x state) (cons 7 '#(7 7 5))))
    (assert (equal? (walk y state) 7))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [state (make-state)])
  (assert (not (unify 4 5 state)))
  (assert (eq? (unify 7 7 state) state))
  (assert (not (eq? (assert (unify x y state)) state)))
  (let ([state (unify x y state)])
    (assert (eq? (unify x y state) state))
    (assert (eq? (unify y x state) state))
    (assert (equal? (walk x state) y))
    (assert (equal? (walk y state) y)))
  (let ([state (unify (cons 4 x) (cons y 7) state)])
    (assert (not (unify x y state)))
    (assert (equal? (walk x state) 7))
    (assert (equal? (walk y state) 4)))
  (let ([state (unify (list 4 x y) (list y 7 y) state)])
    (assert (not (unify x y state)))
    (assert (equal? (walk x state) 7))
    (assert (equal? (walk y state) 4)))
  (assert (not (unify (list 4 x 3) (list y 7 y) state)))
  (assert (unify (list 4 x 4) (list y 7 y) state))
  (assert (not (unify (list x 4 x) (list 7 y) state)))
  (assert (not (unify (list x 4 x 4) (list y y 7 y) state)))
  (assert (not (unify (vector 4 x 3) (vector y 7 y) state)))
  (assert (not (unify (vector x 4 x 4) (vector y y 7 y) state)))
  (assert (unify (vector 4 x 4) (vector y 7 y) state))
  (let ([state (assert (unify (vector x 4 x) (vector y y y) state))])
    (assert (equal? (walk x state) 4))
    (assert (equal? (walk y state) 4))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)]
      [state (make-state)])
  (let ([state (extend-delayed-goals (list x) (lambda (state) (unify y (add1 (walk x state)) state)) state)])
    (assert (state? state))
    (assert (= (length (state-delayed-goals state)) 1))
    (let ([state (extend-substitutions x 4 state)])
      (assert (state? state))
      (assert (equal? (walk x state) 4))
      (assert (equal? (walk y state) 5))
      (assert (= (length (state-delayed-goals state)) 0)))
    (let ([state (extend-substitutions x z state)])
      (assert (state? state))
      (assert (equal? (walk x state) z))
      (assert (equal? (walk y state) y))
      (assert (= (length (state-delayed-goals state)) 1))
      (let ([state (extend-substitutions z 7 state)])
        (assert (state? state))
        (assert (equal? (walk x state) 7))
        (assert (equal? (walk z state) 7))
        (assert (equal? (walk y state) 8))
        (assert (= (length (state-delayed-goals state)) 0)))
      (let ([state (extend-substitutions y 4 state)])
        (assert (state? state))
        (assert (equal? (walk x state) z))
        (assert (equal? (walk z state) z))
        (assert (equal? (walk y state) 4))
        (assert (= (length (state-delayed-goals state)) 1))
        (let ([state (unify x 3 state)])
          (assert (state? state))
          (assert (equal? (walk x state) 3))
          (assert (equal? (walk z state) 3))
          (assert (equal? (walk y state) 4))
          (assert (= (length (state-delayed-goals state)) 0)))
        (let ([state (unify x 4 state)])
          (assert (not state)))))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)]
      [state (make-state)])
  (define (+∘ x y z state)
    (let ([x (walk x state)]
          [y (walk y state)]
          [z (walk z state)])
      (cond [(and (not (var? x)) (not (var? y))) (unify (+ x y) z state)]
            [(and (not (var? x)) (not (var? z))) (unify (- z x) y state)]
            [(and (not (var? y)) (not (var? z))) (unify (- z y) z state)]
            [else (extend-delayed-goals (filter var? (list x y z)) (lambda (state) (+∘ x y z state)) state)])))
  (let ([state (+∘ x y z state)])
    (assert (state? state))
    (assert (equal? x (walk x state)))
    (assert (equal? y (walk y state)))
    (assert (equal? z (walk z state)))
    (let ([state (unify x 5 state)])
      (assert (state? state))
      (assert (equal? 5 (walk x state)))
      (assert (equal? y (walk y state)))
      (assert (equal? z (walk z state)))
      (let ([state (unify 2 y state)])
        (assert (state? state))
        (assert (equal? 5 (walk x state)))
        (assert (equal? 2 (walk y state)))
        (assert (equal? 7 (walk z state))))
      (let ([state (unify 8 z state)])
        (assert (state? state))
        (assert (equal? 5 (walk x state)))
        (assert (equal? 8 (walk z state)))
        (assert (equal? 3 (walk y state)))))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [z (make-var 'z)]
      [w (make-var 'w)]
      [state (make-state)])
  (define (add1∘ x y state)
    (and state
      (let ([x (walk x state)]
            [y (walk y state)])
        (cond [(and (var? x) (var? y)) (extend-delayed-goals (list x y) (lambda (state) (add1∘ x y state)) state)]
              [(var? x) (unify x (sub1 y) state)]
              [(var? y) (unify (add1 x) y state)]
              [else (and (= (add1 x) y) state)]))))
  (let ([state (add1∘ z w (add1∘ z x (add1∘ w y (add1∘ x y state))))])
    (assert (state? state))
    (assert (equal? x (walk x state)))
    (assert (equal? y (walk y state)))
    (assert (equal? z (walk z state)))
    (assert (equal? w (walk w state)))
    (assert (= (length (state-delayed-goals state)) 4))
    (let ([state (unify z 4 state)])
      (assert (state? state))
      (assert (equal? (walk x state) 5))
      (assert (equal? (walk y state) 6))
      (assert (equal? (walk z state) 4))
      (assert (equal? (walk w state) 5))
      (assert (= (length (state-delayed-goals state)) 0))))
  (let ([state (add1∘ x y (add1∘ x z state))])
    (assert (state? state))
    (assert (= (length (state-delayed-goals state)) 2))
    (let ([state (unify x 3 state)])
      (assert (state? state))
      (assert (equal? (walk x state) 3))
      (assert (equal? (walk y state) 4))
      (assert (equal? (walk z state) 4))
      (assert (equal? (walk w state) w))
      (assert (= (length (state-delayed-goals state)) 0)))))

(let ([x (make-var 'x)]
      [y (make-var 'y)]
      [state (make-state)])
  (let*  ([state (unify x 7 state)]
          [state (extend-delayed-goals (list x) (lambda (state) (unify y 3 state)) state)])
      (assert (equal? (walk x state) 7))
      (assert (equal? (dbg (walk y state)) 3))))
