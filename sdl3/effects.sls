#!chezscheme

(library (sdl3 effects)
  (export sdl3)

  (import (chezscheme)
          (prefix (static-effects) effect:)
          (prefix (static-types) types:)
          (prefix (sdl3 types) sdl3-types:))

  (meta define sdl3                     '#:sdl3)
  (meta define sdl3-initialized         '#:sdl3-initialized)
  (meta define sdl3-window              '#:sdl3-window)
  (meta define sdl3-device              '#:sdl3-device)
  (meta define sdl3-device/window-claim '#:sdl3-device/window-claim)

  (export activate-sdl3-initialized!
          deactivate-sdl3-initialized!
          sdl3-initialized?
          require-sdl3-initialized)

  (meta define (activate-sdl3-initialized!)
    (effect:activate! sdl3-initialized))

  (meta define (deactivate-sdl3-initialized!)
    (effect:assert-inactive sdl3-window)
    (effect:assert-inactive sdl3-device)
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
    (unless (types:type>=? window sdl3-types:window-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window-type window))
    (require-sdl3-initialized)
    (effect:activate! window sdl3-window))

  (meta define (deactivate-sdl3-window! window)
    (define-syntax name (identifier-syntax 'deactivate-sdl3-window!))
    (unless (types:type>=? window sdl3-types:window-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window-type window))
    (effect:assert-inactive (list sdl3-device/window-claim window))
    (effect:deactivate! window sdl3-window))

  (meta define (sdl3-active-window?) (effect:active? sdl3-window))

  (meta define require-sdl3-active-window
    (case-lambda
      [() (effect:assert-active sdl3-window)]
      [(window)
        (define-syntax name (identifier-syntax 'require-sdl3-active-window))
        (unless (types:type>=? window sdl3-types:window-type)
          (assertion-violationf name "expected ~s but got ~s" sdl3-types:window-type window))
        (effect:assert-active window sdl3-window)]))

  (export activate-sdl3-device!
          deactivate-sdl3-device!
          sdl3-active-device?
          require-sdl3-active-device)

  (meta define (activate-sdl3-device! device)
    (define-syntax name (identifier-syntax 'activate-sdl3-device!))
    (unless (types:type>=? device sdl3-types:device-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
    (require-sdl3-initialized)
    (effect:activate! device sdl3-device))

  (meta define (deactivate-sdl3-device! device)
    (define-syntax name (identifier-syntax 'deactivate-sdl3-device!))
    (unless (types:type>=? device sdl3-types:device-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
    (effect:assert-inactive (list sdl3-device/window-claim device))
    (effect:deactivate! device sdl3-device))

  (meta define (sdl3-active-device?) (effect:active? sdl3-device))

  (meta define require-sdl3-active-device
    (case-lambda
      [() (effect:assert-active sdl3-device)]
      [(device)
        (define-syntax name (identifier-syntax 'require-sdl3-active-device))
        (unless (types:type>=? device sdl3-types:device-type)
          (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
        (effect:assert-active device sdl3-device)]))

  (export activate-sdl3-device/window-claim!
          deactivate-sdl3-device/window-claim!
          sdl3-active-device/window-claim?
          require-sdl3-active-device/window-claim)

  (meta define (activate-sdl3-device/window-claim! device window)
    (define-syntax name (identifier-syntax 'activate-sdl3-device/window-claim!))
    (unless (types:type>=? device sdl3-types:device-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
    (unless (types:type>=? window sdl3-types:window-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window-type window))
    (require-sdl3-active-device device)
    (require-sdl3-active-window window)
    (effect:activate!
      (list sdl3-device/window-claim device window)
      (list sdl3-device/window-claim device)
      (list sdl3-device/window-claim window)
      sdl3-device/window-claim))

  (meta define (deactivate-sdl3-device/window-claim! device window)
    (define-syntax name (identifier-syntax 'deactivate-sdl3-device/window-claim!))
    (unless (types:type>=? device sdl3-types:device-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
    (unless (types:type>=? window sdl3-types:window-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:window-type window))
    (effect:deactivate!
      (list sdl3-device/window-claim device window)
      (list sdl3-device/window-claim device)
      (list sdl3-device/window-claim window)
      sdl3-device/window-claim))

  (meta define (sdl3-active-device/window-claim?) (effect:active? sdl3-device/window-claim))

  (meta define (require-sdl3-active-device/window-claim device window)
    (define-syntax name (identifier-syntax 'require-sdl3-active-device))
    (unless (types:type>=? device sdl3-types:device-type)
      (assertion-violationf name "expected ~s but got ~s" sdl3-types:device-type device))
    (effect:assert-active
      (list sdl3-device/window-claim device window)
      (list sdl3-device/window-claim device)
      (list sdl3-device/window-claim window)
      sdl3-device/window-claim)))
