#!chezscheme

(import (chezscheme)
        (static-proofs)
        (only (static-analysis)
          static-analysis-time-run
          with-fresh-static-analysis-context)
        (dbg))

(static-analysis-time-run
  (print-gensym 'pretty))

(static-analysis-time-run
  (prove! 'huey 'dewey)
  (assert (not (proven? 'louie)))
  (prove! 'dewey 'louie)
  (assert (proven? 'louie))
  (assert (not (disproven? 'foo)))
  (disprove! 'foo)
  (assert (disproven? 'foo)))
