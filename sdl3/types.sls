#!chezscheme

(library (sdl3 types)
  (export window-type
          device-type
          event-fptr->event
          keyboard-event-type
          mouse-motion-event-type
          mouse-button-event-type
          mouse-wheel-event-type
          event-type)

  (import (chezscheme)
          (only (static-analysis)
            define-axiom
            dynamic-input?)
          (only (static-prelude)
            define-type
            check-type
            structure-type?)
          (only (static-types)
            set-type-of!
            type>=?
            type-unifier)
          (only (sdl3 ffi)
            SDL_Event
            SDL_EVENT_KEY_DOWN
            SDL_EVENT_KEY_UP
            SDL_EVENT_MOUSE_MOTION
            SDL_EVENT_MOUSE_BUTTON_DOWN
            SDL_EVENT_MOUSE_BUTTON_UP
            SDL_EVENT_MOUSE_WHEEL
            SDL_EVENT_QUIT
            SDL_MOUSEWHEEL_FLIPPED)
          (only (amb) amb)
          (dbg))

  ; https://wiki.libsdl.org/SDL3/SDL_Window
  (define-type (window-type #:_ #:_))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDevice
  (define-type (device-type #:_ #:_))

  ; https://wiki.libsdl.org/SDL3/SDL_QuitEvent
  (export quit-event-type)

  (define-record-type (quit-event run-time::make-quit-event run-time::quit-event?)
    [opaque #t])

  (meta define compile-time::make-quit-event (record-constructor (record-type-descriptor quit-event)))
  (meta define compile-time::quit-event? (record-predicate (record-type-descriptor quit-event)))
  (define-type (quit-event-type #:_ t) (compile-time::quit-event? t))

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardEvent
  (export keyboard-event-type
          keyboard-event)

  (define-record-type keyboard-event
    [fields scan-code key-code left-shift? right-shift? left-ctrl? right-ctrl? left-alt? right-alt? down? repeat?]
    [opaque #t])

  (define-type (keyboard-event-type #:_ t) ((record-predicate (record-type-descriptor keyboard-event)) t))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseMotionEvent
  (define-syntax mouse-motion-event-id (identifier-syntax '#:mouse-motion-event))
  (define-type (mouse-motion-event-type #:_ t) (structure-type? t mouse-motion-event-id))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonEvent
  (define-syntax mouse-button-event-id (identifier-syntax '#:mouse-button-event))
  (define-type (mouse-button-event-type #:_ t) (structure-type? t mouse-button-event-id))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseWheelEvent
  (define-syntax mouse-wheel-event-id (identifier-syntax '#:mouse-wheel-event))
  (define-type (mouse-wheel-event-type #:_ t) (structure-type? t mouse-wheel-event-id))

  (define (event-fptr->event event-fptr)
    (assert (ftype-pointer? SDL_Event event-fptr))
    (let ([code (ftype-ref SDL_Event (type) event-fptr)])
      (cond [(or (= code SDL_EVENT_KEY_DOWN) (= code SDL_EVENT_KEY_UP))
              (vector keyboard-event-id
                (ftype-ref    SDL_Event (key scancode)               event-fptr)
                (ftype-ref    SDL_Event (key key)                    event-fptr)
                (= (ftype-ref SDL_Event (key mod left-shift)         event-fptr) 1)
                (= (ftype-ref SDL_Event (key mod right-shift)        event-fptr) 1)
                (= (ftype-ref SDL_Event (key mod left-ctrl)          event-fptr) 1)
                (= (ftype-ref SDL_Event (key mod right-ctrl)         event-fptr) 1)
                (= (ftype-ref SDL_Event (key mod left-alt)           event-fptr) 1)
                (= (ftype-ref SDL_Event (key mod right-alt)          event-fptr) 1)
                (= (ftype-ref SDL_Event (key down)                   event-fptr) 1)
                (= (ftype-ref SDL_Event (key repeat)                 event-fptr) 1))]
            [(= code SDL_EVENT_MOUSE_MOTION)
              (vector mouse-motion-event-id
                (= (ftype-ref SDL_Event (motion state left-button)   event-fptr) 1)
                (= (ftype-ref SDL_Event (motion state middle-button) event-fptr) 1)
                (= (ftype-ref SDL_Event (motion state right-button)  event-fptr) 1)
                (= (ftype-ref SDL_Event (motion state x1-button)     event-fptr) 1)
                (= (ftype-ref SDL_Event (motion state x2-button)     event-fptr) 1)
                (ftype-ref    SDL_Event (motion x)                   event-fptr)
                (ftype-ref    SDL_Event (motion y)                   event-fptr)
                (ftype-ref    SDL_Event (motion xrel)                event-fptr)
                (ftype-ref    SDL_Event (motion yrel)                event-fptr))]
            [(or (= code SDL_EVENT_MOUSE_BUTTON_DOWN) (= code SDL_EVENT_MOUSE_BUTTON_UP))
              (vector mouse-button-event-id
                (ftype-ref    SDL_Event (button button)              event-fptr)
                (= (ftype-ref SDL_Event (button down)                event-fptr) 1)
                (= (ftype-ref SDL_Event (button clicks)              event-fptr) 2)
                (ftype-ref    SDL_Event (button x)                   event-fptr)
                (ftype-ref    SDL_Event (button y)                   event-fptr))]
            [(= code SDL_EVENT_MOUSE_WHEEL)
              (if (= (ftype-ref SDL_Event (wheel direction) event-fptr) SDL_MOUSEWHEEL_FLIPPED)
                  (vector mouse-wheel-event-id
                    (* (ftype-ref SDL_Event (wheel x)                event-fptr) -1)
                    (* (ftype-ref SDL_Event (wheel y)                event-fptr) -1)
                    (ftype-ref    SDL_Event (wheel mouse_x)          event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_y)          event-fptr))
                  (vector mouse-wheel-event-id
                    (ftype-ref    SDL_Event (wheel x)                event-fptr)
                    (ftype-ref    SDL_Event (wheel y)                event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_x)          event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_y)          event-fptr)))]
            [(= code SDL_EVENT_QUIT) (run-time::make-quit-event)]
            [else #f])))

  (define-type (event-type #:_ t)
    ((type-unifier quit-event-type) t)
    (structure-type? t keyboard-event-id)
    (structure-type? t mouse-motion-event-id)
    (structure-type? t mouse-button-event-id)
    (structure-type? t mouse-wheel-event-id))

  (define-axiom (quit-event? x)
    (check-type 1 event-type x)
    (or (type>=? quit-event-type x)
        (and
          (dynamic-input? x)
          (let ([result (amb #t #f)])
            (when result (set-type-of! x (compile-time::make-quit-event)))
            result)))
    ((record-predicate (record-type-descriptor quit-event)) x)))
