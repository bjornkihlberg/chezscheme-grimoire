#!chezscheme

(library (sdl3 effects)
  (export sdl3)

  (import (chezscheme)
          (prefix (static-effects) effect:)
          (prefix (static-types) types:)
          (prefix (sdl3 types) sdl3-types:))

  (meta define sdl3             '#:sdl3)
  (meta define sdl3-initialized '#:sdl3-initialized)
  (meta define sdl3-window      '#:sdl3-window)

  (export activate-sdl3-initialized!
          deactivate-sdl3-initialized!
          sdl3-initialized?
          require-sdl3-initialized)

  (meta define (activate-sdl3-initialized!)
    (effect:activate! sdl3-initialized))

  (meta define (deactivate-sdl3-initialized!)
    (effect:assert-inactive sdl3-window)
    (effect:deactivate! sdl3-initialized))

  (meta define (sdl3-initialized?)
    (effect:active? sdl3-initialized))

  (meta define (require-sdl3-initialized)
    (effect:assert-active sdl3-initialized))

  (export activate-sdl3-window!
          deactivate-sdl3-window!
          sdl3-active-window?
          require-sdl3-active-window)

  (meta define (activate-sdl3-window! window)
    (define-syntax name (identifier-syntax 'activate-sdl3-window!))
    (unless (types:type>=? (types:type-of window) sdl3-types:window)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window window))
    (require-sdl3-initialized)
    (effect:activate! window sdl3-window))

  (meta define (deactivate-sdl3-window! window)
    (define-syntax name (identifier-syntax 'deactivate-sdl3-window!))
    (unless (types:type>=? (types:type-of window) sdl3-types:window)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window window))
    (effect:deactivate! window sdl3-window))

  (meta define (sdl3-active-window?) (effect:active? sdl3-window))

  (meta define (require-sdl3-active-window window)
    (define-syntax name (identifier-syntax 'require-sdl3-active-window))
    (unless (types:type>=? (types:type-of window) sdl3-types:window)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window window))
    (effect:assert-active window sdl3-window)))
