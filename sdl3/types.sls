#!chezscheme

(library (sdl3 types)
  (export make-window
          window?
          make-device
          device?
          quit-event-type
          make-quit-event
          quit-event?
          keyboard-event
          keyboard-event
          mouse-motion-event
          mouse-button-event
          mouse-wheel-event
          event-fptr->event)

  (import (chezscheme)
          (only (static-analysis)
            define-axiom
            dynamic-input?
            dynamic-input-name)
          (prefix (static-types) static-types:)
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
  (meta define-record-type window
    [fields identifier]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(identifier) (new identifier)]))])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDevice
  (meta define-record-type device
    [fields identifier]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(identifier) (new identifier)]))])

  ; https://wiki.libsdl.org/SDL3/SDL_QuitEvent
  (define-record-type (quit-event make-quit-event runtime::quit-event?)
    [opaque #t])

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardEvent
  (define-record-type (keyboard-event make-keyboard-event runtime::keyboard-event?)
    [fields scan-code key-code left-shift? right-shift? left-ctrl? right-ctrl? left-alt? right-alt? pressed? repeated?]
    [protocol (lambda (new)
                (lambda (scan-code key-code left-shift? right-shift? left-ctrl? right-ctrl? left-alt? right-alt? pressed? repeated?)
                  (assert (and (integer? scan-code) (exact? scan-code) (nonnegative? scan-code)))
                  (assert (and (integer? key-code)  (exact? key-code)  (nonnegative? key-code)))
                  (assert (boolean? left-shift?))
                  (assert (boolean? right-shift?))
                  (assert (boolean? left-ctrl?))
                  (assert (boolean? right-ctrl?))
                  (assert (boolean? left-alt?))
                  (assert (boolean? right-alt?))
                  (assert (boolean? pressed?))
                  (assert (boolean? repeated?))
                  (new scan-code key-code left-shift? right-shift? left-ctrl? right-ctrl? left-alt? right-alt? pressed? repeated?)))]
    [opaque #t])

  ; https://wiki.libsdl.org/SDL3/SDL_MouseMotionEvent
  (define-record-type (mouse-motion-event make-mouse-motion-event runtime::mouse-motion-event?)
    [fields left-button-pressed? middle-button-pressed? right-button-pressed? x1-button-pressed? x2-button-pressed? x-position y-position x-relative y-relative]
    [protocol (lambda (new)
                (lambda (left-button-pressed? middle-button-pressed? right-button-pressed? x1-button-pressed? x2-button-pressed? x-position y-position x-relative y-relative)
                  (assert (boolean? left-button-pressed?))
                  (assert (boolean? middle-button-pressed?))
                  (assert (boolean? right-button-pressed?))
                  (assert (boolean? x1-button-pressed?))
                  (assert (boolean? x2-button-pressed?))
                  (assert (and (real? x-position) (inexact? x-position)))
                  (assert (and (real? y-position) (inexact? y-position)))
                  (assert (and (real? x-relative) (inexact? x-relative)))
                  (assert (and (real? y-relative) (inexact? y-relative)))
                  (new left-button-pressed? middle-button-pressed? right-button-pressed? x1-button-pressed? x2-button-pressed? x-position y-position x-relative y-relative)))]
    [opaque #t])

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonEvent
  (define-record-type (mouse-button-event make-mouse-button-event runtime::mouse-button-event?)
    [fields button-index press? double-click? x-position y-position]
    [protocol (lambda (new)
                (lambda (button-index press? double-click? x-position y-position)
                  (assert (and (integer? button-index) (exact? button-index) (<= #x00 button-index #xFF)))
                  (assert (boolean? press?))
                  (assert (boolean? double-click?))
                  (assert (and (real? x-position) (inexact? x-position)))
                  (assert (and (real? y-position) (inexact? y-position)))
                  (new button-index press? double-click? x-position y-position)))]
    [opaque #t])

  ; https://wiki.libsdl.org/SDL3/SDL_MouseWheelEvent
  (define-record-type (mouse-wheel-event make-mouse-wheel-event runtime::mouse-wheel-event?)
    [fields horizontal-scroll vertical-scroll x-position y-position]
    [protocol (lambda (new)
                (lambda (horizontal-scroll vertical-scroll x-position y-position)
                  (assert (and (real? horizontal-scroll) (inexact? horizontal-scroll)))
                  (assert (and (real? vertical-scroll) (inexact? vertical-scroll)))
                  (assert (and (real? x-position) (inexact? x-position)))
                  (assert (and (real? y-position) (inexact? y-position)))
                  (new horizontal-scroll vertical-scroll x-position y-position)))]
    [opaque #t])

  (define (event-fptr->event event-fptr)
    (assert (ftype-pointer? SDL_Event event-fptr))
    (let ([code (ftype-ref SDL_Event (type) event-fptr)])
      (cond [(or (= code SDL_EVENT_KEY_DOWN) (= code SDL_EVENT_KEY_UP))
              (make-keyboard-event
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
              (make-mouse-motion-event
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
              (make-mouse-button-event
                (ftype-ref    SDL_Event (button button)              event-fptr)
                (= (ftype-ref SDL_Event (button down)                event-fptr) 1)
                (= (ftype-ref SDL_Event (button clicks)              event-fptr) 2)
                (ftype-ref    SDL_Event (button x)                   event-fptr)
                (ftype-ref    SDL_Event (button y)                   event-fptr))]
            [(= code SDL_EVENT_MOUSE_WHEEL)
              (if (= (ftype-ref SDL_Event (wheel direction) event-fptr) SDL_MOUSEWHEEL_FLIPPED)
                  (make-mouse-wheel-event
                    (* (ftype-ref SDL_Event (wheel x)                event-fptr) -1)
                    (* (ftype-ref SDL_Event (wheel y)                event-fptr) -1)
                    (ftype-ref    SDL_Event (wheel mouse_x)          event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_y)          event-fptr))
                  (make-mouse-wheel-event
                    (ftype-ref    SDL_Event (wheel x)                event-fptr)
                    (ftype-ref    SDL_Event (wheel y)                event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_x)          event-fptr)
                    (ftype-ref    SDL_Event (wheel mouse_y)          event-fptr)))]
            [(= code SDL_EVENT_QUIT)
              (make-quit-event)]
            [else #f])))

  (let-syntax ([record-type-id (identifier-syntax '#:record-type)])
    (meta define (make-rtd-type rtd)
      (unless (record-type-descriptor? rtd)
        (assertion-violationf 'make-rtd-type "expected record-type-descriptor? but got ~s" rtd))
      (static-types:make-type record-type-id rtd
        (lambda (t)
          (if (static-types:type? t)
              (and
                (eq? (static-types:type-identifier t) record-type-id)
                (eq? (static-types:type-arguments t) rtd))
              ((record-predicate rtd) t))))))

  (meta define quit-event-type (make-rtd-type (record-type-descriptor quit-event)))

  (define-axiom (quit-event? object)
    (or (static-types:type>=? quit-event-type (static-types:type-of object))
        (if (dynamic-input? object)
            (let ([result (amb #t #f)])
              (when result (static-types:set-type-of! object quit-event-type))
              result)
            #f))
    (runtime::quit-event? object))

  (meta eval-when (eval)
    (record-writer (record-type-descriptor window)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#<window")
        (cond [(window-identifier r) =>
                (lambda (x) (put-char textual-output-port #\space)
                            (wr x textual-output-port))])
        (put-char textual-output-port #\>)))

    (record-writer (record-type-descriptor device)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#<device")
        (cond [(device-identifier r) =>
                (lambda (x) (put-char textual-output-port #\space)
                            (wr x textual-output-port))])
        (put-char textual-output-port #\>)))))
