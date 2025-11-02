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
    (activate! 'huey 'dewey 'louie)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'activate!))]
              [else (raise e)])
      (activate! 'louie)
      (assert #f)))

  (with-fresh-static-analysis-context
    (activate! 'louie 'huey)
    (assert (active? 'louie 'huey))
    (deactivate! 'louie)
    (assert (active? 'huey))
    (assert (not (active? 'louie)))
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'deactivate!))]
              [else (raise e)])
      (deactivate! 'huey 'dewey)
      (assert #f)))

  (with-fresh-static-analysis-context
    (activate! 'louie 'huey)
    (assert-active 'huey)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'assert-active))]
              [else (raise e)])
      (assert-active 'dewey)
      (assert #f))
    (assert-inactive 'hey 'ho 'lets 'go)
    (guard (e [(syntax-violation? e) (assert (eq? (condition-who e) 'assert-inactive))]
              [else (raise e)])
      (assert-inactive 'louie)
      (assert #f))))
