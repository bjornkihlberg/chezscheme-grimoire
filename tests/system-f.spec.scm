#!chezscheme

(import (chezscheme)
        (system-f)
        (dbg))

(assert (not (equal? (make-existential #f) (make-existential #f))))
(assert (not (equal? (make-existential 'x) (make-existential 'x))))

(let ([x (make-existential 'x)])
  (assert (equal? x x)))

(assert (string=? (format "~s" (make-existential 'a)) "#[∃ a]"))
(assert (string=? (format "~s" (make-existential #f)) "#∃"))
