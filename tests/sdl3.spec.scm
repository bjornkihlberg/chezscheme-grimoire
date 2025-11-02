#!chezscheme

(import (chezscheme)
        (only (static-analysis)
          static-analysis-time-run
          with-fresh-static-analysis-context)
        (only (static-effects) effect)
        (prefix (static-types) types:)
        (prefix (sdl3) sdl3:)
        (prefix (sdl3 effects) sdl3-effects:)
        (prefix (sdl3 types) sdl3-types:)
        (dbg))

(static-analysis-time-run
  (with-fresh-static-analysis-context
    (assert (not (sdl3-effects:sdl3-initialized?)))
    (guard (e [(syntax-violation? e)
                (assert (eq? (condition-who e) 'Quit))
                (assert (string=? (condition-message e) "deactivation of non-active effect #:sdl3-initialized by"))]
              [else (raise e)])
      (sdl3:Quit)
      (assert #f))
    (assert (eq? (sdl3:Init) (void)))
    (assert (sdl3-effects:sdl3-initialized?))
    (guard (e [(syntax-violation? e)
                (assert (eq? (condition-who e) 'Init))
                (assert (string=? (condition-message e) "activation of active effect #:sdl3-initialized by"))]
              [else (raise e)])
      (sdl3:Init)
      (assert #f))
    (assert (eq? (sdl3:Quit) (void)))
    (assert (not (sdl3-effects:sdl3-initialized?)))
    (guard (e [(syntax-violation? e)
                (assert (eq? (condition-who e) 'effect))
                (assert (string=? (condition-message e) "only effects () are allowed but got (#:sdl3) in"))]
              [else (raise e)])
      (effect () (sdl3:Init))
      (assert #f))))

(static-analysis-time-run
  (with-fresh-static-analysis-context
    (guard (e [(syntax-violation? e)
                (assert (eq? (condition-who e) 'CreateWindow))
                (assert (string=? (condition-message e) "effect #:sdl3-initialized must be active for"))]
              [else (raise e)])
      (sdl3:CreateWindow "hello" 800 600)
      (assert #f))
    (sdl3:Init)
    (assert (not (sdl3-effects:sdl3-active-window?)))
    (let ([result (sdl3:CreateWindow "hello" 800 600)])
      (assert (sdl3-effects:sdl3-active-window?))
      (sdl3-effects:require-sdl3-active-window result)
      (assert (types:type>=? (types:type-of result) sdl3-types:window))
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'Quit))
                  (assert (string=? (condition-message e) "effect #:sdl3-window must be inactive for"))]
                [else (raise e)])
        (sdl3:Quit)
        (assert #f))
      (sdl3:DestroyWindow result)
      (assert (not (sdl3-effects:sdl3-active-window?)))
      (sdl3:Quit))))

#; (core:proof-time-run
  (core:with-fresh-proof-context
    (sdl3:Init)
    (let ([w (sdl3:CreateWindow "hello" 800 600)])
      (assert (sdl3:window? w))
      (assert (equal? (core:active-effects) `(,w sdl3-window sdl3-init)))
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'CreateWindow))
                  (assert (equal? (condition-message e) "duplicate effect ~s activation by"))
                  (assert (eq? (car (condition-irritants e)) 'sdl3-window))]
                [else (raise e)])
        (sdl3:CreateWindow "hello" 800 600)
        (assert #f))
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'Quit))
                  (assert (equal? (condition-message e) "effect ~s must be inactive for"))
                  (assert (eq? (car (condition-irritants e)) 'sdl3-window))]
                [else (raise e)])
        (sdl3:Quit)
        (assert #f))
      (assert (eq? (sdl3:DestroyWindow w) (void)))
      (assert (equal? (core:active-effects) `(sdl3-init))))))

#; (core:proof-time-run
  (core:with-fresh-proof-context
    (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'CreateGPUDevice))
                  (assert (equal? (condition-message e) "effect ~s must be active for"))
                  (assert (eq? (car (condition-irritants e)) 'sdl3-init))]
                [else (raise e)])
      (sdl3:CreateGPUDevice #t)
      (assert #f))
    (sdl3:Init)
    (let ([device (sdl3:CreateGPUDevice #t)])
      (assert (sdl3:device? device))
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'Quit))
                  (assert (equal? (condition-message e) "effect ~s must be inactive for"))
                  (assert (eq? (car (condition-irritants e)) 'sdl3-device))]
                [else (raise e)])
        (sdl3:Quit)
        (assert #f))
      (sdl3:DestroyGPUDevice device)
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'DestroyGPUDevice))
                  (assert (equal? (condition-message e) "deactivation of non-active effect ~s by"))
                  (assert (eq? (car (condition-irritants e)) device))]
                [else (raise e)])
        (sdl3:DestroyGPUDevice device)
        (assert #f)))
    (sdl3:Quit)))

#; (core:proof-time-run
  (core:with-fresh-proof-context
    (sdl3:Init)
    (let ([device (sdl3:CreateGPUDevice #t)]
          [window (sdl3:CreateWindow "Game Engine" 540 320)])
      (sdl3:ClaimWindowForGPUDevice device window)
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'DestroyGPUDevice))
                  (assert (equal? (condition-message e) "effect ~s must be inactive for"))
                  (assert (equal? (car (condition-irritants e)) `(sdl3-device-claimed ,device)))]
                [else (raise e)])
        (sdl3:DestroyGPUDevice device)
        (assert #f))
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'DestroyWindow))
                  (assert (equal? (condition-message e) "effect ~s must be inactive for"))
                  (assert (equal? (car (condition-irritants e)) `(sdl3-window-claimed ,window)))]
                [else (raise e)])
        (sdl3:DestroyWindow window)
        (assert #f))
      (sdl3:ReleaseWindowFromGPUDevice device window)
      (guard (e [(core:proof-condition? e)
                  (assert (eq? (condition-who e) 'ReleaseWindowFromGPUDevice))
                  (assert (equal? (condition-message e) "deactivation of non-active effect ~s by"))
                  (assert (equal? (car (condition-irritants e)) `(sdl3-claimed-for ,device ,window)))]
                [else (raise e)])
        (sdl3:ReleaseWindowFromGPUDevice device window)
        (assert #f))
      (sdl3:DestroyGPUDevice device)
      (sdl3:DestroyWindow window))
    (sdl3:Quit)))

#; (core:proof-time-run
  (core:with-fresh-proof-context
    (sdl3:Init)
    (assert (core:dynamic-input? (sdl3:PollEvent)))
    (assert (core:dynamic-input? (sdl3:PollEvent)))
    (assert (core:dynamic-input? (sdl3:PollEvent)))
    (assert (not (equal?
                  (core:dynamic-input-name (sdl3:PollEvent))
                  (core:dynamic-input-name (sdl3:PollEvent)))))
    (sdl3:Quit)))
