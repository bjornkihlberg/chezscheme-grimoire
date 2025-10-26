#!chezscheme

(import (chezscheme)
        (prefix (sdl3) sdl3:)
        (prefix (proof-check core) core:)
        (proof-check)
        (dbg))

(core:proof-time-run
  (core:with-fresh-proof-context
    (assert (equal? (core:active-effects) '()))
    (guard (e [(core:proof-condition? e) (assert (eq? (condition-who e) 'Quit))]
              [else (raise e)])
      (sdl3:Quit)
      (assert #f))
    (assert (eq? (effect (sdl3) (sdl3:Init)) (void)))
    (assert (equal? (core:active-effects) '(sdl3-init)))
    (guard (e [(core:proof-condition? e) (assert (eq? (condition-who e) 'Init))]
              [else (raise e)])
      (sdl3:Init)
      (assert #f))
    (assert (eq? (effect (sdl3) (sdl3:Quit)) (void)))
    (assert (equal? (core:active-effects) '()))
    (guard (e [(core:proof-condition? e) (assert (eq? (condition-who e) 'effect))]
              [else (raise e)])
      (effect () (sdl3:Init))
      (assert #f))))

(core:proof-time-run
  (core:with-fresh-proof-context
    (guard (e [(core:proof-condition? e)
                (assert (eq? (condition-who e) 'CreateWindow))
                (assert (equal? (condition-message e) "effect ~s must be active for"))
                (assert (eq? (car (condition-irritants e)) 'sdl3-init))]
              [else (raise e)])
      (sdl3:CreateWindow "hello" 800 600)
      (assert #f))))

(core:proof-time-run
  (assert (not (eq? (sdl3:types:make-window) (sdl3:types:make-window)))))

(core:proof-time-run
  (core:with-fresh-proof-context
    (sdl3:Init)
    (let ([w (sdl3:CreateWindow "hello" 800 600)])
      (assert (sdl3:types:window? w))
      (assert (equal? (core:active-effects) `(,w sdl3-window sdl3-init)))
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'CreateWindow))
                  (assert (equal? (condition-message e) "duplicate effect ~s activation by"))
                  (assert (eq? (car (condition-irritants e)) 'sdl3-window))]
                [else (raise e)])
        (sdl3:CreateWindow "hello" 800 600)
        (assert #f))
      (assert (eq? (sdl3:DestroyWindow w) (void)))
      (assert (equal? (core:active-effects) `(sdl3-init))))))
