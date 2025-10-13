#!chezscheme

(library (sdl3 window)
  (export window-title
          with-window
          get-window-width
          get-window-height
          acquire-gpu-command-buffer
          submit-gpu-command-buffer)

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
    [fields (mutable handle)]
    [opaque #t])

  (define-record-type sdl3-gpu-device
    [fields (mutable handle)]
    [opaque #t])

  (define-record-type sdl3-gpu-command-buffer
    [fields (mutable handle) thread-id]
    [opaque #t])

  (define (acquire-gpu-command-buffer gpu-device)
    (meta-cond [(= (optimize-level) 0)
                  (unless (sdl3-gpu-device? gpu-device) (errorf 'acquire-gpu-command-buffer "expected gpu-device but got ~s" gpu-device))
                  (unless (sdl3-gpu-device-handle gpu-device) (error 'acquire-gpu-command-buffer "gpu-device is released"))])
    (let ([handle (SDL_AcquireGPUCommandBuffer (sdl3-gpu-device-handle gpu-device))])
      (if (ftype-pointer-null? handle)
          (error 'acquire-gpu-command-buffer "unable to acquire command buffer")
          (make-sdl3-gpu-command-buffer handle (get-thread-id)))))

  (define (submit-gpu-command-buffer gpu-command-buffer)
    (meta-cond [(= (optimize-level) 0)
                  (unless (sdl3-gpu-command-buffer? gpu-command-buffer) (errorf 'submit-gpu-command-buffer "expected gpu-command-buffer but got ~s" gpu-command-buffer))
                  (unless (sdl3-gpu-command-buffer-handle gpu-command-buffer) (error 'submit-gpu-command-buffer "command buffer is already submitted"))
                  (unless (equal? (sdl3-gpu-command-buffer-thread-id gpu-command-buffer) (get-thread-id))
                    (error 'submit-gpu-command-buffer "command buffer may only be submitted on the same thread it was acquired on"))])
    (if (zero? (SDL_SubmitGPUCommandBuffer (sdl3-gpu-command-buffer-handle gpu-command-buffer)))
        (error 'submit-gpu-command-buffer "unable to submit command buffer")
        (sdl3-gpu-command-buffer-handle-set! gpu-command-buffer #f)))

  (define (with-window width height on-window)
    (define (err msg) (error 'with-window msg))
    (unless (and (procedure? on-window) (logbit? 2 (procedure-arity-mask on-window)))
      (err "expected on-window to be an arity 2 procedure"))
    (load-sdl3-shared-object)
    (when (zero? (SDL_Init SDL_INIT_VIDEO)) (err "unable to initialize sdl3"))
    (let ([window #f]
          [gpu-device #f]
          [window-claimed? #f])
      (dynamic-wind
        (delay (begin (let ([handle (SDL_CreateWindow (window-title) width height SDL_WINDOW_VULKAN)])
                        (if (ftype-pointer-null? handle)
                            (err "unable to create window")
                            (set! window (make-sdl3-window handle))))
                      (let ([handle (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV 1 "vulkan")])
                        (if (ftype-pointer-null? handle)
                            (err "unable to create gpu device")
                            (set! gpu-device (make-sdl3-gpu-device handle))))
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
                      (when (and gpu-device (sdl3-gpu-device-handle gpu-device))
                        (SDL_DestroyGPUDevice (sdl3-gpu-device-handle gpu-device))
                        (sdl3-gpu-device-handle-set! gpu-device #t)
                        (set! gpu-device #f))
                      (when (and window (sdl3-window-handle window))
                        (SDL_DestroyWindow (sdl3-window-handle window))
                        (sdl3-window-handle-set! window #t)
                        (set! window #f))
                      (SDL_Quit)))))))
