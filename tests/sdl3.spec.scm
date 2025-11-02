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

(static-analysis-time-run
  (with-fresh-static-analysis-context
    (guard (e [(syntax-violation? e)
                (assert (eq? (condition-who e) 'CreateGPUDevice))
                (assert (string=? (condition-message e) "effect #:sdl3-initialized must be active for"))]
              [else (raise e)])
      (sdl3:CreateGPUDevice #f)
      (assert #f))
    (sdl3:Init)
    (assert (not (sdl3-effects:sdl3-active-device?)))
    (let ([result (sdl3:CreateGPUDevice #t)])
      (assert (sdl3-effects:sdl3-active-device?))
      (sdl3-effects:require-sdl3-active-device result)
      (assert (types:type>=? (types:type-of result) sdl3-types:device))
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'Quit))
                  (assert (string=? (condition-message e) "effect #:sdl3-device must be inactive for"))]
                [else (raise e)])
        (sdl3:Quit)
        (assert #f))
      (sdl3:DestroyGPUDevice result)
      (assert (not (sdl3-effects:sdl3-active-device?)))
      (sdl3:Quit))))

(static-analysis-time-run
  (with-fresh-static-analysis-context
    (sdl3:Init)
    (let ([device (sdl3:CreateGPUDevice #t)]
          [window (sdl3:CreateWindow "SDL3" 800 600)])
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'ReleaseWindowFromGPUDevice))
                  (assert (string=? (condition-message e) "deactivation of non-active effect (#:sdl3-device/window-claim #[dynamic-input #:sdl3-device] #[dynamic-input #:sdl3-window]) by"))]
                [else (raise e)])
        (sdl3:ReleaseWindowFromGPUDevice device window)
        (assert #f))
      (sdl3:ClaimWindowForGPUDevice device window)
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'DestroyGPUDevice))
                  (assert (string=? (condition-message e) "effect (#:sdl3-device/window-claim #[dynamic-input #:sdl3-device]) must be inactive for"))]
                [else (raise e)])
        (sdl3:DestroyGPUDevice device)
        (assert #f))
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'DestroyWindow))
                  (assert (string=? (condition-message e) "effect (#:sdl3-device/window-claim #[dynamic-input #:sdl3-window]) must be inactive for"))]
                [else (raise e)])
        (sdl3:DestroyWindow window)
        (assert #f))
      (sdl3:ReleaseWindowFromGPUDevice device window)
      (guard (e [(syntax-violation? e)
                  (assert (eq? (condition-who e) 'ReleaseWindowFromGPUDevice))
                  (assert (string=? (condition-message e) "deactivation of non-active effect (#:sdl3-device/window-claim #[dynamic-input #:sdl3-device] #[dynamic-input #:sdl3-window]) by"))]
                [else (raise e)])
        (sdl3:ReleaseWindowFromGPUDevice device window)
        (assert #f))
      (sdl3:DestroyGPUDevice device)
      (sdl3:DestroyWindow window)
      (sdl3:Quit))))
