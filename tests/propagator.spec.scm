#!chezscheme

(import (chezscheme)
        (hash-set)
        (propagator)
        (amb)
        (dbg))

(assert (unbound? (cell-state (make-cell 'c))))
(assert (string=? (format #f "~s" (make-cell 'c))
                  "#[cell c #1 #:unbound]"))

(cut!)

(let ([c (make-cell 'c)])
  (define c-hash (equal-hash c))
  (assert (= c-hash (equal-hash c)))
  (send-message! c 42)
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #2 42]"))
  (send-message! c 42)
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #2 42]"))
  (let ([x (make-cell 'c)])
    (send-message! x 42)
    (assert (not (= (equal-hash c) (equal-hash x))))))
