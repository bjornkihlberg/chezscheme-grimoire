#!chezscheme

(library (sdl3)
  (export Init
          Quit)

  (import (chezscheme)
          (only (proof-check core) define-axiom)
          (proof-check)
          (sdl3 ffi))

  (define-axiom (Init)
    (effect (sdl3) (safe-effect-activation! 'Init 'sdl3-init))
    (begin (assert (positive? (SDL_Init SDL_INIT_VIDEO))) (void)))

  (define-axiom (Quit)
    (effect (sdl3) (safe-effect-deactivation! 'Quit 'sdl3-init))
    (SDL_Quit))

  (load-sdl3-shared-object))
