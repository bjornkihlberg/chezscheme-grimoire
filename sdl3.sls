#!chezscheme

(library (sdl3)
  (export Init
          Quit
          CreateWindow
          DestroyWindow
          CreateGPUDevice
          DestroyGPUDevice
          ClaimWindowForGPUDevice
          ReleaseWindowFromGPUDevice)

  (import (chezscheme)
          (only (proof-check core) define-axiom)
          (prefix (except (proof-check core) define-axiom) core:)
          (proof-check)
          (prefix (sdl3 types) types:)
          (sdl3 ffi)
          (only (ffi) ftype-null->false)
          (dbg))

  (export (import (only (sdl3 types) window? device?)))

  (meta define (exact-positive-integer? x) (and (integer? x) (exact? x) (positive? x)))

  ; https://wiki.libsdl.org/SDL3/SDL_Init
  (define-axiom (Init)
    (effect (sdl3) (effect-activation! 'Init 'sdl3-init))
    (begin (assert (positive? (SDL_Init SDL_INIT_VIDEO))) (void)))

  ; https://wiki.libsdl.org/SDL3/SDL_Quit
  (define-axiom (Quit)
    (effect (sdl3)
      (define name 'Quit)
      (ensure-inactive-effect name 'sdl3-window)
      (ensure-inactive-effect name 'sdl3-device)
      (effect-deactivation! name 'sdl3-init))
    (SDL_Quit))

  ; https://wiki.libsdl.org/SDL3/SDL_CreateWindow
  (define-axiom (CreateWindow title width height)
    (effect (sdl3)
      (define name 'CreateWindow)
      (nth-arg-check name 1 string? title)
      (nth-arg-check name 2 exact-positive-integer? width)
      (nth-arg-check name 3 exact-positive-integer? height)
      (ensure-active-effect name 'sdl3-init)
      (let ([window (types:make-window)])
        (effect-activation! name 'sdl3-window)
        (effect-activation! name window)
        window))
    (SDL_CreateWindow title width height SDL_WINDOW_VULKAN))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyWindow
  (define-axiom (DestroyWindow window)
    (effect (sdl3)
      (define name 'DestroyWindow)
      (nth-arg-check name 1 types:window? window)
      (ensure-inactive-effect name `(sdl3-window-claimed ,window))
      (effect-deactivation! name window)
      (effect-deactivation! name 'sdl3-window))
    (SDL_DestroyWindow window))

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUDevice
  (define-axiom (CreateGPUDevice debug-mode)
    (effect (sdl3)
      (define name 'CreateGPUDevice)
      (nth-arg-check name 1 boolean? debug-mode)
      (ensure-active-effect name 'sdl3-init)
      (let ([device (types:make-device)])
        (effect-activation! name 'sdl3-device)
        (effect-activation! name device)
        device))
    (assert (ftype-null->false (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV (if debug-mode 1 0) "vulkan"))))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyGPUDevice
  (define-axiom (DestroyGPUDevice device)
    (effect (sdl3)
      (define name 'DestroyGPUDevice)
      (nth-arg-check name 1 types:device? device)
      (ensure-inactive-effect name `(sdl3-device-claimed ,device))
      (effect-deactivation! name device)
      (effect-deactivation! name 'sdl3-device))
    (SDL_DestroyGPUDevice device))

  ; https://wiki.libsdl.org/SDL3/SDL_ClaimWindowForGPUDevice
  (define-axiom (ClaimWindowForGPUDevice device window)
    (effect (sdl3)
      (define name 'ClaimWindowForGPUDevice)
      (nth-arg-check name 1 types:device? device)
      (nth-arg-check name 2 types:window? window)
      (ensure-active-effect name device)
      (ensure-active-effect name window)
      (effect-activation! name `(sdl3-claimed-for ,device ,window))
      (effect-activation! name `(sdl3-device-claimed ,device))
      (effect-activation! name `(sdl3-window-claimed ,window)))
    (begin (assert (positive? (SDL_ClaimWindowForGPUDevice device window))) (void)))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseWindowFromGPUDevice
  (define-axiom (ReleaseWindowFromGPUDevice device window)
    (effect (sdl3)
      (define name 'ReleaseWindowFromGPUDevice)
      (nth-arg-check name 1 types:device? device)
      (nth-arg-check name 2 types:window? window)
      (effect-deactivation! name `(sdl3-claimed-for ,device ,window))
      (effect-deactivation! name `(sdl3-device-claimed ,device))
      (effect-deactivation! name `(sdl3-window-claimed ,window)))
    (SDL_ReleaseWindowFromGPUDevice device window))

  ; TODO PollEvent
  ; TODO SetWindowRelativeMouseMode
  ; TODO WarpMouseInWindow
  ; TODO GetError
  ; TODO GetTicks
  ; TODO WaitForGPUIdle
  ; TODO GetWindowSizeInPixels
  ; TODO AcquireGPUCommandBuffer
  ; TODO SubmitGPUCommandBuffer
  ; TODO SubmitGPUCommandBufferAndAcquireFence
  ; TODO WaitForGPUFences
  ; TODO ReleaseGPUFence
  ; TODO WaitAndAcquireGPUSwapchainTexture
  ; TODO BeginGPURenderPass
  ; TODO EndGPURenderPass
  ; TODO GetGPUSwapchainTextureFormat
  ; TODO CreateGPUShader
  ; TODO ReleaseGPUShader
  ; TODO CreateGPUGraphicsPipeline
  ; TODO ReleaseGPUGraphicsPipeline
  ; TODO BindGPUGraphicsPipeline
  ; TODO CreateGPUBuffer
  ; TODO ReleaseGPUBuffer
  ; TODO CreateGPUTransferBuffer
  ; TODO ReleaseGPUTransferBuffer
  ; TODO MapGPUTransferBuffer
  ; TODO UnmapGPUTransferBuffer
  ; TODO BeginGPUCopyPass
  ; TODO EndGPUCopyPass
  ; TODO UploadToGPUBuffer
  ; TODO BindGPUVertexBuffers
  ; TODO BindGPUIndexBuffer
  ; TODO DrawGPUPrimitives
  ; TODO DrawGPUIndexedPrimitives
  ; TODO DrawGPUIndexedPrimitivesIndirect
  ; TODO PushGPUVertexUniformData
  ; TODO CreateGPUTexture
  ; TODO ReleaseGPUTexture
  ; TODO UploadToGPUTexture
  ; TODO CreateGPUSampler
  ; TODO ReleaseGPUSampler
  ; TODO BindGPUFragmentSamplers
  ; TODO GenerateMipmapsForGPUTexture

  (load-sdl3-shared-object))
