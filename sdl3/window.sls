#!chezscheme

(library (sdl3 window)
  (export sdl3-window?
          sdl3-gpu-device?
          sdl3-gpu-command-buffer?
          sdl3-gpu-texture?
          sdl3-gpu-texture-handle
          window-title
          with-window
          get-window-width
          get-window-height
          acquire-gpu-command-buffer
          submit-gpu-command-buffer
          wait-and-acquire-gpu-swapchain-texture
          begin-gpu-render-pass
          end-gpu-render-pass)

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
    [fields handle]
    [opaque #t])

  (define-record-type sdl3-gpu-texture
    [fields handle]
    [opaque #t])

  (define-record-type sdl3-gpu-render-pass
    [fields handle]
    [opaque #t])

  (define (acquire-gpu-command-buffer gpu-device)
    (let ([handle (SDL_AcquireGPUCommandBuffer (sdl3-gpu-device-handle gpu-device))])
      (if (ftype-pointer-null? handle)
          (error 'acquire-gpu-command-buffer "unable to acquire command buffer")
          (make-sdl3-gpu-command-buffer handle))))

  (define (submit-gpu-command-buffer gpu-command-buffer)
    (when (zero? (SDL_SubmitGPUCommandBuffer (sdl3-gpu-command-buffer-handle gpu-command-buffer)))
      (errorf 'submit-gpu-command-buffer "unable to submit ~s" gpu-command-buffer)))

  (define (wait-and-acquire-gpu-swapchain-texture gpu-command-buffer window)
    (let ([gpu-texture-fptr (ftype-alloc SDL_GPUTexture*)])
      (if (zero? (SDL_WaitAndAcquireGPUSwapchainTexture
                  (sdl3-gpu-command-buffer-handle gpu-command-buffer)
                  (sdl3-window-handle window)
                  gpu-texture-fptr 0 0))
          (begin (ftype-free gpu-texture-fptr) (error 'wait-and-acquire-gpu-swapchain-texture "unable to acquire swapchain texture"))
          (begin0 (make-sdl3-gpu-texture (ftype-ref SDL_GPUTexture* () gpu-texture-fptr))
                  (ftype-free gpu-texture-fptr)))))

  (define begin-gpu-render-pass
    (case-lambda
      [(gpu-command-buffer color-targets) (begin-gpu-render-pass gpu-command-buffer color-targets 1)]
      [(gpu-command-buffer color-targets n) (begin-gpu-render-pass gpu-command-buffer color-targets n #f)]
      [(gpu-command-buffer color-targets n depth-target)
        (let ([handle (SDL_BeginGPURenderPass
                        (sdl3-gpu-command-buffer-handle gpu-command-buffer)
                        color-targets n
                        (or depth-target (make-ftype-pointer SDL_GPUDepthStencilTargetInfo 0)))])
          (if (ftype-pointer-null? handle)
              (error 'begin-gpu-render-pass "unable to begin render pass")
              (make-sdl3-gpu-render-pass handle)))]))

  (define (end-gpu-render-pass gpu-render-pass)
    (SDL_EndGPURenderPass (sdl3-gpu-render-pass-handle gpu-render-pass)))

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
                      (ftype-free width-fptr)
                      (ftype-free height-fptr))))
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
