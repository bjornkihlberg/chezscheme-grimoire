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

  (define (with-window width height on-window)
    (define (err msg) (error 'with-window msg))
    (load-sdl3-shared-object)
    (when (zero? (SDL_Init SDL_INIT_VIDEO)) (err "unable to initialize sdl3"))
    (let ([window-handle #f]
          [gpu-handle #f]
          [window-claimed? #f])
      (dynamic-wind
        (delay (begin (set! window-handle (SDL_CreateWindow (window-title) width height SDL_WINDOW_VULKAN))
                      (when (ftype-pointer-null? window-handle)
                        (set! window-handle #f)
                        (err "unable to create window"))
                      (set! gpu-handle (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV 1 "vulkan"))
                      (when (ftype-pointer-null? gpu-handle)
                        (set! gpu-handle #f)
                        (err "unable to create gpu device"))
                      (if (zero? (SDL_ClaimWindowForGPUDevice gpu-handle window-handle))
                          (err "unable to claim window for device")
                          (set! window-claimed? #t))))
        (lambda ()
          (define-values (width height)
            (let ([width-fptr (ftype-alloc int)] [height-fptr (ftype-alloc int)])
              (assert (not (zero? (SDL_GetWindowSizeInPixels window-handle width-fptr height-fptr))))
              (begin0 (values (ftype-ref int () width-fptr) (ftype-ref int () height-fptr))
                      (free-ftype width-fptr)
                      (free-ftype height-fptr))))
          (parameterize ([window-width width] [window-height height])
            (void)))
        (delay (begin (when window-claimed?
                        (SDL_ReleaseWindowFromGPUDevice gpu-handle window-handle)
                        (set! window-claimed? #f))
                      (when gpu-handle
                        (SDL_DestroyGPUDevice gpu-handle)
                        (set! gpu-handle #f))
                      (when window-handle
                        (SDL_DestroyWindow window-handle)
                        (set! window-handle #f))
                      (SDL_Quit)))))))
