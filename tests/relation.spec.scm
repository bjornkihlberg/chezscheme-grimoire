#!chezscheme

(import (chezscheme)
        (relation)
        (dbg))

(assert (not (equal? (make-var 'a) (make-var 'a))))

(let ([x (make-var 'a)]) (assert (equal? x x)))

(assert (string=? (format "~s" (make-var 'a)) "#[var a]"))
(assert (string=? (format "~s" (make-var)) "#<var>"))
