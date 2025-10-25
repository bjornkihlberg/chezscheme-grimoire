#!chezscheme

(library (sdl3)
  (export Init
          Quit
          CreateWindow
          DestroyWindow)

  (import (chezscheme)
          (only (proof-check core) define-axiom proof-violation active-effects)
          (proof-check)
          (prefix (sdl3 types) types:)
          (sdl3 ffi))

  (export types:make-window
          types:window?)

  (meta define (exact-positive-integer? x) (and (integer? x) (exact? x) (positive? x)))

  ; https://wiki.libsdl.org/SDL3/SDL_Init
  (define-axiom (Init)
    (effect (sdl3) (safe-effect-activation! 'Init 'sdl3-init))
    (begin (assert (positive? (SDL_Init SDL_INIT_VIDEO))) (void)))

  ; https://wiki.libsdl.org/SDL3/SDL_Quit
  (define-axiom (Quit)
    (effect (sdl3) (safe-effect-deactivation! 'Quit 'sdl3-init))
    (SDL_Quit))

  ; https://wiki.libsdl.org/SDL3/SDL_CreateWindow
  (define-axiom (CreateWindow title width height)
    (effect (sdl3)
      (unless (string? title) (proof-violation 'CreateWindow "expected (string? title) but got ~s" title))
      (unless (exact-positive-integer? width) (proof-violation 'CreateWindow "expected (exact-positive-integer? width) but got ~s" width))
      (unless (exact-positive-integer? height) (proof-violation 'CreateWindow "expected (exact-positive-integer? height) but got ~s" height))
      (unless (memq 'sdl3-init (active-effects)) (proof-violation 'CreateWindow "sdl3 must be initialized before creating a window"))
      (safe-effect-activation! 'CreateWindow 'sdl3-window)
      (let ([window (types:make-window)])
        (safe-effect-activation! 'CreateWindow window)
        window))
    (SDL_CreateWindow title width height SDL_WINDOW_VULKAN))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyWindow
  (define-axiom (DestroyWindow window)
    (effect (sdl3)
      (unless (types:window? window) (proof-violation 'DestroyWindow "expected (window? window) but got ~s" window))
      (safe-effect-deactivation! 'DestroyWindow window)
      (safe-effect-deactivation! 'DestroyWindow 'sdl3-window))
    (DestroyWindow window))

  (load-sdl3-shared-object))
