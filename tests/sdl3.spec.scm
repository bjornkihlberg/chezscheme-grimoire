#!chezscheme

(import (chezscheme)
        (prefix (sdl3) sdl3:)
        (proof-check core)
        (proof-check)
        (dbg))

(proof-time-run
  (with-fresh-proof-context
    (assert (equal? (active-effects) '()))
    (guard (e [(proof-condition? e) (assert (eq? (condition-who e) 'Quit))]
              [else (raise e)])
      (sdl3:Quit)
      (assert #f))
    (assert (eq? (effect (sdl3) (sdl3:Init)) (void)))
    (assert (equal? (active-effects) '(sdl3-init)))
    (guard (e [(proof-condition? e) (assert (eq? (condition-who e) 'Init))]
              [else (raise e)])
      (sdl3:Init)
      (assert #f))
    (assert (eq? (effect (sdl3) (sdl3:Quit)) (void)))
    (assert (equal? (active-effects) '()))
    (guard (e [(proof-condition? e) (assert (eq? (condition-who e) 'effect))]
              [else (raise e)])
      (effect () (sdl3:Init))
      (assert #f))))
