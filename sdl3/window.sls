#!chezscheme

(library (sdl3 window)
  (export window-title
          with-window
          get-window-width
          get-window-height)

  (import (chezscheme)
          (sdl3 window core)
          (utilities)
          (ffi))

  (define window-width (make-parameter #f))

  (define window-height (make-parameter #f))

  (define window-title
    (make-parameter "SDL3"
        (lambda (t) (or (and (string? t) t)
                        (errorf 'window-title "expected string but got ~s" t)))))

  (define (get-window-width) (window-width))

  (define (get-window-height) (window-height))

  (define-record-type sdl3-window
    [fields handle (mutable released)]
    [opaque #t])

  (define-record-type sdl3-gpu-device
    [fields handle (mutable released)]
    [opaque #t])

  (define (with-window width height on-window)
    (define (err msg) (error 'with-window msg))
    (unless (and (procedure? on-window) (logbit? 2 (procedure-arity-mask on-window)))
      (err "expected on-window to be arity 2 procedure"))
    (load-sdl3-shared-object)
    (when (zero? (SDL_Init SDL_INIT_VIDEO)) (err "unable to initialize sdl3"))
    (let ([window #f]
          [gpu-device #f]
          [window-claimed? #f])
      (dynamic-wind
        (delay (begin (let ([handle (SDL_CreateWindow (window-title) width height SDL_WINDOW_VULKAN)])
                        (if (ftype-pointer-null? handle)
                            (err "unable to create window")
                            (set! window (make-sdl3-window handle #f))))
                      (let ([handle (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV 1 "vulkan")])
                        (if (ftype-pointer-null? handle)
                            (err "unable to create gpu device")
                            (set! gpu-device (make-sdl3-gpu-device handle #f))))
                      (if (zero? (SDL_ClaimWindowForGPUDevice (sdl3-gpu-device-handle gpu-device) (sdl3-window-handle window)))
                          (err "unable to claim window for device")
                          (set! window-claimed? #t))))
        (lambda ()
          (define-values (width height)
            (let ([width-fptr (ftype-alloc int)] [height-fptr (ftype-alloc int)])
              (assert (not (zero? (SDL_GetWindowSizeInPixels (sdl3-window-handle window) width-fptr height-fptr))))
              (begin0 (values (ftype-ref int () width-fptr) (ftype-ref int () height-fptr))
                      (free-ftype width-fptr)
                      (free-ftype height-fptr))))
          (parameterize ([window-width width] [window-height height])
            (on-window window gpu-device)))
        (delay (begin (when window-claimed?
                        (SDL_ReleaseWindowFromGPUDevice (sdl3-gpu-device-handle gpu-device) (sdl3-window-handle window))
                        (set! window-claimed? #f))
                      (when gpu-device
                        (assert (not (sdl3-gpu-device-released gpu-device)))
                        (SDL_DestroyGPUDevice (sdl3-gpu-device-handle gpu-device))
                        (sdl3-gpu-device-released-set! gpu-device #t)
                        (set! gpu-device #f))
                      (when window
                        (assert (not (sdl3-window-released window)))
                        (SDL_DestroyWindow (sdl3-window-handle window))
                        (sdl3-window-released-set! window #t)
                        (set! window #f))
                      (SDL_Quit)))))))
