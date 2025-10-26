#!chezscheme

(library (sdl3)
  (export Init
          Quit
          CreateWindow
          DestroyWindow)

  (import (chezscheme)
          (only (proof-check core) define-axiom)
          (prefix (except (proof-check core) define-axiom) core:)
          (proof-check)
          (prefix (sdl3 types) types:)
          (sdl3 ffi)
          (dbg))

  (export types:make-window
          types:window?)

  (meta define (exact-positive-integer? x) (and (integer? x) (exact? x) (positive? x)))

  ; https://wiki.libsdl.org/SDL3/SDL_Init
  (define-axiom (Init)
    (effect (sdl3) (safe-effect-activation! 'Init #f 'sdl3-init))
    (begin (assert (positive? (SDL_Init SDL_INIT_VIDEO))) (void)))

  ; https://wiki.libsdl.org/SDL3/SDL_Quit
  (define-axiom (Quit)
    (effect (sdl3) (safe-effect-deactivation! 'Quit #f 'sdl3-init))
    (SDL_Quit))

  ; https://wiki.libsdl.org/SDL3/SDL_CreateWindow
  (define-axiom (CreateWindow title width height)
    (effect (sdl3)
      (nth-arg-check 'CreateWindow 1 string? title)
      (nth-arg-check 'CreateWindow 2 exact-positive-integer? width)
      (nth-arg-check 'CreateWindow 3 exact-positive-integer? height)
      (unless (memq 'sdl3-init (core:active-effects)) (core:proof-violation 'CreateWindow #f #f "sdl3 must be initialized before creating a window"))
      (safe-effect-activation! 'CreateWindow #f 'sdl3-window)
      (let ([window (types:make-window)])
        (safe-effect-activation! 'CreateWindow #f window)
        window))
    (SDL_CreateWindow title width height SDL_WINDOW_VULKAN))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyWindow
  (define-axiom (DestroyWindow window)
    (effect (sdl3)
      (unless (types:window? window) (core:proof-violation 'DestroyWindow #f #f "expected (window? window) but got ~s" window))
      (safe-effect-deactivation! 'DestroyWindow #f window)
      (safe-effect-deactivation! 'DestroyWindow #f 'sdl3-window))
    (DestroyWindow window))

  ; TODO PollEvent
  ; TODO SetWindowRelativeMouseMode
  ; TODO WarpMouseInWindow
  ; TODO GetError
  ; TODO GetTicks
  ; TODO CreateGPUDevice
  ; TODO DestroyGPUDevice
  ; TODO WaitForGPUIdle
  ; TODO ClaimWindowForGPUDevice
  ; TODO ReleaseWindowFromGPUDevice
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
