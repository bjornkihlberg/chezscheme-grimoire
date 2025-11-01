#!chezscheme

(import (chezscheme)
        (static-effects)
        (only (static-analysis)
          static-analysis-time-run
          with-fresh-static-analysis-context)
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
      (assert #f)))

  (with-fresh-static-analysis-context
    (activate-linear-effects! 'huey 'dewey 'louie)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'activate-linear-effects!))]
              [else (raise e)])
      (activate-linear-effects! 'louie)
      (assert #f)))

  (with-fresh-static-analysis-context
    (activate-linear-effects! 'louie 'huey)
    (deactivate-linear-effects! 'louie)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'deactivate-linear-effects!))]
              [else (raise e)])
      (deactivate-linear-effects! 'huey 'dewey)
      (assert #f)))

  (with-fresh-static-analysis-context
    (activate-linear-effects! 'louie 'huey)
    (ensure-active-linear-effects 'huey)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'ensure-active-linear-effects))]
              [else (raise e)])
      (ensure-active-linear-effects 'dewey)
      (assert #f))
    (ensure-inactive-linear-effects 'hey 'ho 'lets 'go)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'ensure-inactive-linear-effects))]
              [else (raise e)])
      (ensure-inactive-linear-effects 'louie)
      (assert #f))))
