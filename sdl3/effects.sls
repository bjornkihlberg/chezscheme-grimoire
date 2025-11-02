#!chezscheme

(library (sdl3 effects)
  (export sdl3)

  (import (chezscheme)
          (prefix (static-effects) effect:))

  (meta define sdl3             '#:sdl3)
  (meta define sdl3-initialized '#:sdl3-initialized)

  (export activate-sdl3-initialized!
          deactivate-sdl3-initialized!
          sdl3-initialized?
          require-sdl3-initialized)

  (meta define (activate-sdl3-initialized!)   (effect:activate!     sdl3-initialized))
  (meta define (deactivate-sdl3-initialized!) (effect:deactivate!   sdl3-initialized))
  (meta define (sdl3-initialized?)            (effect:active?       sdl3-initialized))
  (meta define (require-sdl3-initialized)     (effect:assert-active sdl3-initialized))

  )
