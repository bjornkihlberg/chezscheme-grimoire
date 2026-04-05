#!chezscheme

(import (chezscheme)
        (propagator)
        (amb)
        (dbg))

(assert (unbound? (cell-state (make-cell 'c))))
(assert (string=? (format #f "~s" (make-cell 'c))
                  "#[cell c unbound]"))
