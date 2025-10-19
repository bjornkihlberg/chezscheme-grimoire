#!chezscheme

(library (sdl3)
  (export)

  (import (chezscheme)
          (resource)
          (sdl3 ffi)
          (utilities)
          (ffi))

  (define window/device (make-parameter #f))

  (export with-window)
  (define (with-window title width height f)
    (cond [(window/device) (error 'with-window "called within the context of existing window")]
          [else
            (let*/critical-defer ([(SDL_Init SDL_INIT_VIDEO)                    (SDL_Quit)]
                                  [window                                       (SDL_CreateWindow title width height SDL_WINDOW_VULKAN)
                                                                                (SDL_DestroyWindow window)]
                                  [device                                       (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV 1 "vulkan")
                                                                                (SDL_DestroyGPUDevice device)]
                                  [(SDL_ClaimWindowForGPUDevice device window)  (SDL_ReleaseWindowFromGPUDevice device window)])
              (parameterize ([window/device (cons window device)])
                (f)))]))

  (export (rename [make-gpu-buffer gpu-buffer])
          gpu-buffer?
          gpu-buffer-handle
          gpu-buffer-type
          gpu-buffer-size)
  (define-record-type gpu-buffer
    [parent resource]
    [fields handle type size]
    [protocol (lambda (new)
                (lambda (type size)
                  (cond [(window/device) =>
                          (lambda (window/device)
                            (use ([create-info-fptr (ftype-calloc SDL_GPUBufferCreateInfo)])
                              (case type
                                [vertex                     (ftype-set! SDL_GPUBufferCreateInfo (usage vertex)                create-info-fptr 1)]
                                [index                      (ftype-set! SDL_GPUBufferCreateInfo (usage index)                 create-info-fptr 1)]
                                [vertex/index               (ftype-set! SDL_GPUBufferCreateInfo (usage vertex)                create-info-fptr 1)
                                                            (ftype-set! SDL_GPUBufferCreateInfo (usage index)                 create-info-fptr 1)]
                                [indirect                   (ftype-set! SDL_GPUBufferCreateInfo (usage indirect)              create-info-fptr 1)]
                                [graphics-storage-read      (ftype-set! SDL_GPUBufferCreateInfo (usage graphics-storage-read) create-info-fptr 1)]
                                [compute-storage-read       (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-read)  create-info-fptr 1)]
                                [compute-storage-write      (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-write) create-info-fptr 1)]
                                [compute-storage-read/write (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-read)  create-info-fptr 1)
                                                            (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-write) create-info-fptr 1)]
                                [else (errorf 'gpu-buffer "unknown type ~s" type)])
                              (ftype-set! SDL_GPUBufferCreateInfo (size) create-info-fptr size)
                              (let ([handle (or (ftype-null->false (SDL_CreateGPUBuffer (cdr window/device) create-info-fptr))
                                                (error 'gpu-buffer "unable to create buffer"))])
                                ((new (delay (SDL_ReleaseGPUBuffer (cdr window/device) handle))) handle type size))))]
                        [else (error 'gpu-buffer "GPU device has not been initialized")])))])

  (load-sdl3-shared-object)

  (record-writer (record-type-descriptor gpu-buffer)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#<gpu-buffer ")
      (wr (gpu-buffer-type r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (gpu-buffer-size r) textual-output-port)
      (put-char textual-output-port #\>))))
