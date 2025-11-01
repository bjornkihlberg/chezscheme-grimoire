#!chezscheme

(import (chezscheme)
        (static-effects)
        (only (static-analysis)
          static-analysis-time-run)
        (dbg))

(static-analysis-time-run
  (print-gensym 'pretty))

(static-analysis-time-run
  (effect (1 2 3)
    (void))

  (effect (1 2 3)
    (effect (1 3 2)
      (void)))

  (effect (1 2 3)
    (effect (3 2)
      (void)))

  (effect (1 2 3)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'effect))]
              [else (raise e)])
      (effect (3 4 2)
        (void))
      (assert #f))))
