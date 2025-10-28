#!chezscheme

(library (sdl3)
  (export Init
          Quit
          CreateWindow
          DestroyWindow
          CreateGPUDevice
          DestroyGPUDevice
          ClaimWindowForGPUDevice
          ReleaseWindowFromGPUDevice
          PollEvent)

  (import (chezscheme)
          (only (proof-check core) define-axiom)
          (prefix (except (proof-check core) define-axiom) core:)
          (proof-check)
          (prefix (sdl3 types) types:)
          (sdl3 ffi)
          (only (ffi) ftype-null->false)
          (only (amb) amb)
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

  (define-syntax sdl3-poll-event-result (identifier-syntax '#:sdl3-poll-event-result))

  ; https://wiki.libsdl.org/SDL3/SDL_PollEvent
  (define-axiom (PollEvent)
    (effect (sdl3)
      (define name 'PollEvent)
      (ensure-active-effect name 'sdl3-init)
      (core:make-dynamic-input `(,sdl3-poll-event-result ,(gensym))))
    (let*  ([event-bv (make-immobile-bytevector (ftype-sizeof SDL_Event))]
            [event-fptr (make-ftype-pointer SDL_Event (object->reference-address event-bv))])
      (let loop ()
        (and (positive? (SDL_PollEvent event-fptr))
          (or (types:event-fptr->event event-fptr)
              (loop))))))

  (define-type-predicate keyboard-event?
    (record-type-descriptor types:keyboard-event)
    (record-predicate (record-type-descriptor types:keyboard-event)))

  (define-type-accessor types:keyboard-event scan-code (keyboard-event-scan-code x)
    (set-type-of! 'keyboard-event-scan-code x 'int)
    (prove! 'keyboard-event-scan-code `(<= 0 ,x)))

  (define-type-accessor types:keyboard-event key-code (keyboard-event-key-code x)
    (set-type-of! 'keyboard-event-key-code x 'int)
    (prove! 'keyboard-event-key-code x `(<= 0 ,x)))

  (define-type-accessor types:keyboard-event left-shift? (keyboard-event-left-shift? x)
    (set-type-of! 'keyboard-event-left-shift? x 'boolean))

  (define-type-accessor types:keyboard-event right-shift? (keyboard-event-right-shift? x)
    (set-type-of! 'keyboard-event-right-shift? x 'boolean))

  (define-type-accessor types:keyboard-event left-ctrl? (keyboard-event-left-ctrl? x)
    (set-type-of! 'keyboard-event-left-ctrl? x 'boolean))

  (define-type-accessor types:keyboard-event right-ctrl? (keyboard-event-right-ctrl? x)
    (set-type-of! 'keyboard-event-right-ctrl? x 'boolean))

  (define-type-accessor types:keyboard-event left-alt? (keyboard-event-left-alt? x)
    (set-type-of! 'keyboard-event-left-alt? x 'boolean))

  (define-type-accessor types:keyboard-event right-alt? (keyboard-event-right-alt? x)
    (set-type-of! 'keyboard-event-right-alt? x 'boolean))

  (define-type-accessor types:keyboard-event pressed? (keyboard-event-pressed? x)
    (set-type-of! 'keyboard-event-pressed? x 'boolean))

  (define-type-accessor types:keyboard-event repeated? (keyboard-event-repeated? x)
    (set-type-of! 'keyboard-event-repeated? x 'boolean))

  (define-type-predicate mouse-motion-event?
    (record-type-descriptor types:mouse-motion-event)
    (record-predicate (record-type-descriptor types:mouse-motion-event)))

  (define-type-accessor types:mouse-motion-event left-button-pressed? (mouse-motion-event-left-button-pressed? x)
    (set-type-of! 'mouse-motion-event-left-button-pressed? x 'boolean))

  (define-type-accessor types:mouse-motion-event middle-button-pressed? (mouse-motion-event-middle-button-pressed? x)
    (set-type-of! 'mouse-motion-event-middle-button-pressed? x 'boolean))

  (define-type-accessor types:mouse-motion-event right-button-pressed? (mouse-motion-event-right-button-pressed? x)
    (set-type-of! 'mouse-motion-event-right-button-pressed? x 'boolean))

  (define-type-accessor types:mouse-motion-event x1-button-pressed? (mouse-motion-event-x1-button-pressed? x)
    (set-type-of! 'mouse-motion-event-x1-button-pressed? x 'boolean))

  (define-type-accessor types:mouse-motion-event x2-button-pressed? (mouse-motion-event-x2-button-pressed? x)
    (set-type-of! 'mouse-motion-event-x2-button-pressed? x 'boolean))

  (define-type-accessor types:mouse-motion-event x-position (mouse-motion-event-x-position x)
    (set-type-of! 'mouse-motion-event-x-position x 'float))

  (define-type-accessor types:mouse-motion-event y-position (mouse-motion-event-y-position x)
    (set-type-of! 'mouse-motion-event-y-position x 'float))

  (define-type-accessor types:mouse-motion-event x-relative (mouse-motion-event-x-relative x)
    (set-type-of! 'mouse-motion-event-x-relative x 'float))

  (define-type-accessor types:mouse-motion-event y-relative (mouse-motion-event-y-relative x)
    (set-type-of! 'mouse-motion-event-y-relative x 'float))

  (define-type-predicate quit-event?
    (record-type-descriptor types:quit-event)
    (record-predicate (record-type-descriptor types:quit-event)))

  (define-type-predicate mouse-button-event?
    (record-type-descriptor types:mouse-button-event)
    (record-predicate (record-type-descriptor types:mouse-button-event)))

  (define-type-accessor types:mouse-button-event button-index (mouse-button-event-button-index x)
    (set-type-of! 'mouse-button-event-button-index x 'int)
    (prove! 'keyboard-event-scan-code `(<= #x00 ,x))
    (prove! 'keyboard-event-scan-code `(<= ,x #xFF)))

  (define-type-accessor types:mouse-button-event press? (mouse-button-event-press? x)
    (set-type-of! 'mouse-button-event-press? x 'boolean))

  (define-type-accessor types:mouse-button-event double-click? (mouse-button-event-double-click? x)
    (set-type-of! 'mouse-button-event-double-click? x 'boolean))

  (define-type-accessor types:mouse-button-event x-position (mouse-button-event-x-position x)
    (set-type-of! 'mouse-button-event-x-position x 'float))

  (define-type-accessor types:mouse-button-event y-position (mouse-button-event-y-position x)
    (set-type-of! 'mouse-button-event-y-position x 'float))

  (define-type-predicate mouse-wheel-event?
    (record-type-descriptor types:mouse-wheel-event)
    (record-predicate (record-type-descriptor types:mouse-wheel-event)))

  (define-type-accessor types:mouse-wheel-event horizontal-scroll (mouse-wheel-event-horizontal-scroll x)
    (set-type-of! 'mouse-wheel-event-horizontal-scroll x 'float))

  (define-type-accessor types:mouse-wheel-event vertical-scroll (mouse-wheel-event-vertical-scroll x)
    (set-type-of! 'mouse-wheel-event-vertical-scroll x 'float))

  (define-type-accessor types:mouse-wheel-event x-position (mouse-wheel-event-x-position x)
    (set-type-of! 'mouse-wheel-event-x-position x 'float))

  (define-type-accessor types:mouse-wheel-event y-position (mouse-wheel-event-y-position x)
    (set-type-of! 'mouse-wheel-event-y-position x 'float))

  ; TODO WaitAndAcquireGPUSwapchainTexture
  ; TODO BeginGPURenderPass
  ; TODO EndGPURenderPass
  ; TODO AcquireGPUCommandBuffer
  ; TODO SubmitGPUCommandBuffer

  ; TODO SetWindowRelativeMouseMode
  ; TODO WarpMouseInWindow
  ; TODO GetError
  ; TODO GetTicks
  ; TODO WaitForGPUIdle
  ; TODO GetWindowSizeInPixels
  ; TODO SubmitGPUCommandBufferAndAcquireFence
  ; TODO WaitForGPUFences
  ; TODO ReleaseGPUFence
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
