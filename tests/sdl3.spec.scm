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

(proof-time-run
  (with-fresh-proof-context
    (guard (e [(proof-condition? e) (assert (eq? (condition-who e) 'CreateWindow))
                                    (assert (equal? (condition-message e) "sdl3 must be initialized before creating a window"))]
              [else (raise e)])
      (sdl3:CreateWindow "hello" 800 600)
      (assert #f))))

(proof-time-run
  (assert (not (eq? (sdl3:types:make-window) (sdl3:types:make-window)))))

(proof-time-run
  (with-fresh-proof-context
    (sdl3:Init)
    (let ([w (sdl3:CreateWindow "hello" 800 600)])
      (assert (sdl3:types:window? w))
      (assert (equal? (active-effects) `(,w sdl3-window sdl3-init)))
      (guard (e [(proof-condition? e) (assert (eq? (condition-who e) 'CreateWindow))
                                      (assert (equal? (condition-message e) "effect ~s is already active"))
                                      (assert (eq? (car (condition-irritants e)) 'sdl3-window))]
                [else (raise e)])
        (sdl3:CreateWindow "hello" 800 600)
        (assert #f))
      (assert (eq? (sdl3:DestroyWindow w) (void)))
      (assert (equal? (active-effects) `(sdl3-init))))))
