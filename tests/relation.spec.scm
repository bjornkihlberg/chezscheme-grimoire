#!chezscheme

(import (chezscheme)
        (relation)
        (dbg))

(assert (not (equal? (make-var 'a) (make-var 'a))))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))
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
  (let ([state (extend-substitutions x y (extend-substitutions y 2 state))])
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
