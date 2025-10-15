#!chezscheme

(library (sdl3 window)
  (export (rename [SDL_GetTicks get-ticks]))

  (import (chezscheme)
          (sdl3 window core)
          (utilities)
          (ffi)
          (dbg))

  (define window-width (make-parameter #f))

  (define window-height (make-parameter #f))

  (define release-stack (make-parameter #f))

  (export window-title)
  (define window-title
    (make-parameter "SDL3"
        (lambda (t) (or (and (string? t) t)
                        (errorf 'window-title "expected string but got ~s" t)))))

  (export get-window-width)
  (define (get-window-width) (window-width))

  (export get-window-height)
  (define (get-window-height) (window-height))

  (export sdl3-window?)
  (define-record-type sdl3-window
    [fields (mutable handle)]
    [opaque #t])

  (export sdl3-gpu-device?)
  (define-record-type sdl3-gpu-device
    [fields (mutable handle)]
    [opaque #t])

  (export sdl3-gpu-command-buffer?)
  (define-record-type sdl3-gpu-command-buffer
    [fields (mutable handle)]
    [opaque #t])

  (export sdl3-gpu-fence?)
  (define-record-type sdl3-gpu-fence
    [fields (mutable handle) (mutable awaited?)]
    [opaque #t])

  (export sdl3-gpu-texture?)
  (define-record-type sdl3-gpu-texture
    [fields handle]
    [opaque #t])

  (export sdl3-gpu-render-pass?)
  (define-record-type sdl3-gpu-render-pass
    [fields handle]
    [opaque #t])

  (export sdl3-texture-format?)
  (define-record-type sdl3-texture-format
    [fields value]
    [opaque #t])

  (export sdl3-gpu-buffer? sdl3-gpu-buffer-usages sdl3-gpu-buffer-size)
  (define-record-type sdl3-gpu-buffer
    [fields (mutable handle) usages size]
    [opaque #t])

  (export sdl3-gpu-transfer-buffer? sdl3-gpu-transfer-buffer-mapped? sdl3-gpu-transfer-buffer-usage sdl3-gpu-transfer-buffer-size)
  (define-record-type sdl3-gpu-transfer-buffer
    [fields (mutable handle) (mutable mapped?) usage size]
    [opaque #t])

  (export sdl3-gpu-copy-pass?)
  (define-record-type sdl3-gpu-copy-pass
    [fields (mutable handle)]
    [opaque #t])

  (export (rename [make-sdl3-color sdl3-color])
          sdl3-color-red
          sdl3-color-green
          sdl3-color-blue
          sdl3-color-alpha)
  (define-record-type sdl3-color
    [fields red green blue alpha]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [() (make 0.0 0.0 0.0)]
                    [(r g b) (make r g b 1.0)]
                    [(r g b a)
                      (meta-cond
                        [(= (optimize-level) 0)
                          (unless (<= 0.0 r 1.0) (errorf 'make-sdl3-color "expected (<= 0.0 r 1.0) but got ~s" r))
                          (unless (<= 0.0 g 1.0) (errorf 'make-sdl3-color "expected (<= 0.0 g 1.0) but got ~s" g))
                          (unless (<= 0.0 b 1.0) (errorf 'make-sdl3-color "expected (<= 0.0 b 1.0) but got ~s" b))
                          (unless (<= 0.0 a 1.0) (errorf 'make-sdl3-color "expected (<= 0.0 a 1.0) but got ~s" a))])
                      (new r g b a)])))])

  (export (rename [make-sdl3-gpu-color-target-info sdl3-gpu-color-target-info])
          sdl3-gpu-color-target-info?
          sdl3-gpu-color-target-info-clear-color
          sdl3-gpu-color-target-info-load-operation
          sdl3-gpu-color-target-info-store-operation)
  (define-record-type sdl3-gpu-color-target-info
    [fields clear-color load-operation store-operation]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [() (make (make-sdl3-color))]
                    [(clear-color) (make clear-color 'clear)]
                    [(clear-color load-operation) (make clear-color load-operation 'store)]
                    [(clear-color load-operation store-operation)
                      (meta-cond
                        [(= (optimize-level) 0)
                          (unless (sdl3-color? clear-color)
                            (errorf 'make-sdl3-gpu-color-target-info "expected (sdl3-color? clear-color) but got ~s" clear-color))
                          (unless (memq load-operation '(load clear #f))
                            (errorf 'make-sdl3-gpu-color-target-info "expected (memq load-operation '(load clear #f)) but got ~s" load-operation))
                          (unless (memq store-operation '(store #f resolve resolve-and-store))
                            (errorf 'make-sdl3-gpu-color-target-info "expected (memq store-operation '(store #f resolve resolve-and-store)) but got ~s" store-operation))])
                      (new clear-color load-operation store-operation)])))])

  (export (rename [make-sdl3-gpu-color-target sdl3-gpu-color-target])
          sdl3-gpu-color-target?
          sdl3-gpu-color-target-information)
  (define-record-type sdl3-gpu-color-target
    [fields texture information]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(texture) (make texture (make-sdl3-gpu-color-target-info))]
                    [(texture information)
                      (meta-cond
                        [(= (optimize-level) 0)
                          (unless (sdl3-gpu-texture? texture)
                            (errorf 'make-sdl3-gpu-color-target "expected (sdl3-gpu-texture? texture) but got ~s" texture))
                          (unless (sdl3-gpu-color-target-info? information)
                            (errorf 'make-sdl3-gpu-color-target "expected (sdl3-gpu-color-target-info? information) but got ~s" information))])
                      (new texture information)])))])

  (export acquire-gpu-command-buffer)
  (define (acquire-gpu-command-buffer gpu-device)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'wait-for-gpu-fences "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'wait-for-gpu-fences "expected (sdl3-gpu-device-handle gpu-device) but got ~s" gpu-device))])
    (let ([handle (SDL_AcquireGPUCommandBuffer (sdl3-gpu-device-handle gpu-device))])
      (if (ftype-pointer-null? handle)
          (error 'acquire-gpu-command-buffer "unable to acquire command buffer")
          (make-sdl3-gpu-command-buffer handle))))

  (export submit-gpu-command-buffer)
  (define (submit-gpu-command-buffer gpu-command-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-command-buffer? gpu-command-buffer)
          (errorf 'submit-gpu-command-buffer "expected (sdl3-gpu-command-buffer? gpu-command-buffer) but got ~s" gpu-command-buffer))
        (unless (sdl3-gpu-command-buffer-handle gpu-command-buffer)
          (errorf 'submit-gpu-command-buffer "~s is submitted" gpu-command-buffer))])
    (if (zero? (SDL_SubmitGPUCommandBuffer (sdl3-gpu-command-buffer-handle gpu-command-buffer)))
        (errorf 'submit-gpu-command-buffer "unable to submit ~s" gpu-command-buffer)
        (sdl3-gpu-command-buffer-handle-set! gpu-command-buffer #f)))

  (export submit-gpu-command-buffer-and-acquire-fence)
  (define (submit-gpu-command-buffer-and-acquire-fence gpu-command-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-command-buffer? gpu-command-buffer)
          (errorf 'submit-gpu-command-buffer-and-acquire-fence "expected (sdl3-gpu-command-buffer? gpu-command-buffer) but got ~s" gpu-command-buffer))
        (unless (sdl3-gpu-command-buffer-handle gpu-command-buffer)
          (errorf 'submit-gpu-command-buffer-and-acquire-fence "~s is submitted" gpu-command-buffer))])
    (let ([handle (SDL_SubmitGPUCommandBufferAndAcquireFence (sdl3-gpu-command-buffer-handle gpu-command-buffer))])
      (when (ftype-pointer-null? handle) (error 'submit-gpu-command-buffer-and-acquire-fence "unable to acquire fence"))
      (sdl3-gpu-command-buffer-handle-set! gpu-command-buffer #f)
      (make-sdl3-gpu-fence handle #f)))

  (export wait-for-gpu-fences)
  (define wait-for-gpu-fences
    (case-lambda
      [(gpu-device gpu-fences) (wait-for-gpu-fences gpu-device #t gpu-fences)]
      [(gpu-device wait-all? gpu-fences)
        (meta-cond
          [(= (optimize-level) 0)
            (unless (sdl3-gpu-device? gpu-device)
              (errorf 'wait-for-gpu-fences "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
            (unless (sdl3-gpu-device-handle gpu-device)
              (errorf 'wait-for-gpu-fences "expected (sdl3-gpu-device-handle gpu-device) but got ~s" gpu-device))
            (unless (boolean? wait-all?)
              (errorf 'wait-for-gpu-fences "expected (boolean? wait-all?) but got ~s" wait-all?))
            (unless (and (list? gpu-fences) (pair? gpu-fences))
              (errorf 'wait-for-gpu-fences "expected (and (list? gpu-fences) (pair? gpu-fences)) but got ~s" gpu-fences))
            (for-each
              (lambda (gpu-fence)
                (unless (sdl3-gpu-fence? gpu-fence)
                  (errorf 'wait-for-gpu-fences "expected (sdl3-gpu-fence? (list-ref gpu-fence i)) but got ~s" gpu-fence))
                (unless (sdl3-gpu-fence-handle gpu-fence)
                  (errorf 'wait-for-gpu-fences "~s is released" gpu-fence))
                (when (sdl3-gpu-fence-awaited? gpu-fence)
                  (errorf 'wait-for-gpu-fences "~s is already awaited" gpu-fence)))
              gpu-fences)])
        (let* ([n (length gpu-fences)] [gpu-fences-fptr (ftype-calloc n SDL_GPUFence*)])
          (do ([i 0 (add1 i)] [gpu-fences gpu-fences (cdr gpu-fences)])
              ((null? gpu-fences) (assert (= i n)))
            (ftype-set! SDL_GPUFence* () gpu-fences-fptr i (sdl3-gpu-fence-handle (car gpu-fences))))
          (if (zero? (SDL_WaitForGPUFences (sdl3-gpu-device-handle gpu-device) (if wait-all? 1 0) gpu-fences-fptr n))
              (error 'wait-for-gpu-fences "unable to wait for fences")
              (for-each (lambda (gpu-fence) (sdl3-gpu-fence-awaited?-set! gpu-fence #t)) gpu-fences)))]))

  (export release-gpu-fence)
  (define (release-gpu-fence gpu-device gpu-fence)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'release-gpu-fence "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'release-gpu-fence "expected (sdl3-gpu-device-handle gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-fence? gpu-fence)
          (errorf 'release-gpu-fence "expected (sdl3-gpu-fence? gpu-fence) but got ~s" gpu-fence))
        (unless (sdl3-gpu-fence-handle gpu-fence)
          (errorf 'release-gpu-fence "~s is already released" gpu-fence))])
    (SDL_ReleaseGPUFence (sdl3-gpu-device-handle gpu-device) (sdl3-gpu-fence-handle gpu-fence)))

  (export wait-and-acquire-gpu-swapchain-texture)
  (define (wait-and-acquire-gpu-swapchain-texture gpu-command-buffer window)
    (let ([gpu-texture-fptr (ftype-alloc SDL_GPUTexture*)])
      (if (zero? (SDL_WaitAndAcquireGPUSwapchainTexture
                  (sdl3-gpu-command-buffer-handle gpu-command-buffer)
                  (sdl3-window-handle window)
                  gpu-texture-fptr 0 0))
          (begin (ftype-free gpu-texture-fptr) (error 'wait-and-acquire-gpu-swapchain-texture "unable to acquire swapchain texture"))
          (begin0 (make-sdl3-gpu-texture (ftype-ref SDL_GPUTexture* () gpu-texture-fptr))
                  (ftype-free gpu-texture-fptr)))))

  (export begin-gpu-render-pass)
  (define begin-gpu-render-pass
    (case-lambda
      [(gpu-command-buffer color-targets) (begin-gpu-render-pass gpu-command-buffer color-targets #f)]
      [(gpu-command-buffer color-targets depth-target)
        (meta-cond
          [(= (optimize-level) 0)
            (unless (sdl3-gpu-command-buffer? gpu-command-buffer)
              (errorf 'begin-gpu-render-pass "expected (sdl3-gpu-command-buffer? gpu-command-buffer) but got ~s" gpu-command-buffer))
            (unless (sdl3-gpu-command-buffer-handle gpu-command-buffer)
              (errorf 'begin-gpu-render-pass "~s is submitted" gpu-command-buffer))
            (unless (vector? color-targets)
              (errorf 'begin-gpu-render-pass "expected (vector? color-targets) but got ~s" color-targets))
            (if (>= (vector-length color-targets) 1)
                (do ([index (sub1 (vector-length color-targets)) (sub1 index)])
                    ((negative? index))
                  (unless (sdl3-gpu-color-target? (vector-ref color-targets index))
                    (errorf 'begin-gpu-render-pass "expected (sdl3-gpu-color-target? color-targets[~s]) but got ~s" index (vector-ref color-targets index))))
                (errorf 'begin-gpu-render-pass "expected (>= (vector-length color-targets) 1) but got ~s" (vector-length color-targets)))
            (when depth-target todo)])
        (let* ([n (vector-length color-targets)] [color-targets-fptr (ftype-calloc n SDL_GPUColorTargetInfo)])
          (do ([index (sub1 n) (sub1 index)])
              ((negative? index))
            (let*  ([color-target (vector-ref color-targets index)]
                    [color-target-information (sdl3-gpu-color-target-information color-target)]
                    [clear-color (sdl3-gpu-color-target-info-clear-color color-target-information)])
              (ftype-set! SDL_GPUColorTargetInfo (texture)       color-targets-fptr index
                (sdl3-gpu-texture-handle (sdl3-gpu-color-target-texture color-target)))
              (ftype-set! SDL_GPUColorTargetInfo (clear_color r) color-targets-fptr index (sdl3-color-red   clear-color))
              (ftype-set! SDL_GPUColorTargetInfo (clear_color g) color-targets-fptr index (sdl3-color-green clear-color))
              (ftype-set! SDL_GPUColorTargetInfo (clear_color b) color-targets-fptr index (sdl3-color-blue  clear-color))
              (ftype-set! SDL_GPUColorTargetInfo (clear_color a) color-targets-fptr index (sdl3-color-alpha clear-color))
              (ftype-set! SDL_GPUColorTargetInfo (load_op)       color-targets-fptr index
                (case (sdl3-gpu-color-target-info-load-operation color-target-information)
                  [load  SDL_GPU_LOADOP_LOAD]
                  [clear SDL_GPU_LOADOP_CLEAR]
                  [#f    SDL_GPU_LOADOP_DONT_CARE]
                  [else  (assert-unreachable)]))
              (ftype-set! SDL_GPUColorTargetInfo (store_op)      color-targets-fptr index
                (case (sdl3-gpu-color-target-info-store-operation color-target-information)
                  [store             SDL_GPU_STOREOP_STORE]
                  [#f                SDL_GPU_STOREOP_DONT_CARE]
                  [resolve           SDL_GPU_STOREOP_RESOLVE]
                  [resolve-and-store SDL_GPU_STOREOP_RESOLVE_AND_STORE]
                  [else  (assert-unreachable)]))))
          (let ([handle (SDL_BeginGPURenderPass
                        (sdl3-gpu-command-buffer-handle gpu-command-buffer)
                        color-targets-fptr n
                        (if depth-target todo (ftype-null SDL_GPUDepthStencilTargetInfo)))])
            (ftype-free color-targets-fptr)
            (if (ftype-pointer-null? handle)
                (error 'begin-gpu-render-pass "unable to begin render pass")
                (make-sdl3-gpu-render-pass handle))))]))

  (export end-gpu-render-pass)
  (define (end-gpu-render-pass gpu-render-pass)
    (SDL_EndGPURenderPass (sdl3-gpu-render-pass-handle gpu-render-pass)))

  (export create-gpu-buffer)
  (define (create-gpu-buffer gpu-device usages data)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'create-gpu-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'create-gpu-buffer "~s is released" gpu-device))
        (unless (list? usages)
          (errorf 'create-gpu-buffer "expected (list? usages) but got ~s" usages))
        (for-each
          (lambda (usage)
            (unless (memq usage '(vertex index indirect graphics-storage-read compute-storage-read compute-storage-write))
              (errorf 'create-gpu-buffer "expected (memq (list-ref usages i) '(vertex index indirect graphics-storage-read compute-storage-read compute-storage-write)) but got ~s" usage)))
          usages)
        (unless (bytevector? data)
          (errorf 'create-gpu-buffer "expected (bytevector? data) but got ~s" data))
        (unless (positive? (bytevector-length data))
          (error 'create-gpu-buffer "expected (positive? (bytevector-length data))"))
        (unless (zero? (mod (bytevector-length data) 4))
          (errorf 'create-gpu-buffer "expected (zero? (mod (bytevector-length data) 4)) but got ~s" (mod (bytevector-length data) 4)))])
    (let ([create-info-fptr (ftype-calloc SDL_GPUBufferCreateInfo)])
      (ftype-set! SDL_GPUBufferCreateInfo (size) create-info-fptr (bytevector-length data))
      (for-each
        (lambda (usage)
          (case usage
            [vertex                (ftype-set! SDL_GPUBufferCreateInfo (usage vertex               ) create-info-fptr 1)]
            [index                 (ftype-set! SDL_GPUBufferCreateInfo (usage index                ) create-info-fptr 1)]
            [indirect              (ftype-set! SDL_GPUBufferCreateInfo (usage indirect             ) create-info-fptr 1)]
            [graphics-storage-read (ftype-set! SDL_GPUBufferCreateInfo (usage graphics-storage-read) create-info-fptr 1)]
            [compute-storage-read  (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-read ) create-info-fptr 1)]
            [compute-storage-write (ftype-set! SDL_GPUBufferCreateInfo (usage compute-storage-write) create-info-fptr 1)]
            [else (assert-unreachable)]))
        usages)
      (let ([handle (SDL_CreateGPUBuffer (sdl3-gpu-device-handle gpu-device) create-info-fptr)])
        (ftype-free create-info-fptr)
        (when (ftype-pointer-null? handle) (error 'create-gpu-buffer "unable to create gpu buffer"))
        (let ([result (make-sdl3-gpu-buffer handle usages (bytevector-length data))])
          (let ([rs (release-stack)]) (release-stack (delay (begin (when (sdl3-gpu-buffer-handle result) (release-gpu-buffer gpu-device result)) (rs)))))
          result))))

  (export release-gpu-buffer)
  (define (release-gpu-buffer gpu-device gpu-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'release-gpu-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'release-gpu-buffer "~s is released" gpu-device))
        (unless (sdl3-gpu-buffer? gpu-buffer)
          (errorf 'release-gpu-buffer "expected (sdl3-gpu-buffer? gpu-buffer) but got ~s" gpu-buffer))
        (unless (sdl3-gpu-buffer-handle gpu-buffer)
          (errorf 'release-gpu-buffer "~s is released" gpu-buffer))])
    (SDL_ReleaseGPUBuffer (sdl3-gpu-device-handle gpu-device) (sdl3-gpu-buffer-handle gpu-buffer))
    (sdl3-gpu-buffer-handle-set! gpu-buffer #f))

  (export create-gpu-transfer-buffer)
  (define create-gpu-transfer-buffer
    (case-lambda
      [(gpu-device size) (create-gpu-transfer-buffer gpu-device size 'upload)]
      [(gpu-device size usage)
        (meta-cond
          [(= (optimize-level) 0)
            (unless (sdl3-gpu-device? gpu-device)
              (errorf 'create-gpu-transfer-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
            (unless (sdl3-gpu-device-handle gpu-device)
              (errorf 'create-gpu-transfer-buffer "~s is released" gpu-device))
            (unless (memq usage '(upload download))
              (errorf 'create-gpu-transfer-buffer "expected (memq usage '(upload download)) but got ~s" usage))
            (unless (positive? size)
              (error 'create-gpu-transfer-buffer "expected (positive? size)"))
            (unless (zero? (mod size 4))
              (errorf 'create-gpu-transfer-buffer "expected (zero? (mod size 4)) but got ~s" (mod size 4)))])
        (let ([create-info-fptr (ftype-calloc SDL_GPUTransferBufferCreateInfo)])
          (ftype-set! SDL_GPUTransferBufferCreateInfo (usage) create-info-fptr
            (case usage
              [upload   SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD]
              [download SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD]
              [else (assert-unreachable)]))
          (ftype-set! SDL_GPUTransferBufferCreateInfo (size) create-info-fptr size)
          (let ([handle (SDL_CreateGPUTransferBuffer (sdl3-gpu-device-handle gpu-device) create-info-fptr)])
            (ftype-free create-info-fptr)
            (when (ftype-pointer-null? handle) (error 'create-gpu-transfer-buffer "unable to create gpu transfer buffer"))
            (let ([result (make-sdl3-gpu-transfer-buffer handle #f usage size)])
              (let ([rs (release-stack)]) (release-stack (delay (begin (when (sdl3-gpu-transfer-buffer-handle result) (release-gpu-transfer-buffer gpu-device result)) (rs)))))
              result)))]))

  (export release-gpu-transfer-buffer)
  (define (release-gpu-transfer-buffer gpu-device gpu-transfer-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'release-gpu-transfer-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'release-gpu-transfer-buffer "~s is released" gpu-device))
        (unless (sdl3-gpu-transfer-buffer? gpu-transfer-buffer)
          (errorf 'release-gpu-transfer-buffer "expected (sdl3-gpu-transfer-buffer? gpu-transfer-buffer) but got ~s" gpu-transfer-buffer))
        (unless (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer)
          (errorf 'release-gpu-transfer-buffer "~s is released" gpu-transfer-buffer))])
    (SDL_ReleaseGPUTransferBuffer (sdl3-gpu-device-handle gpu-device) (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer))
    (sdl3-gpu-transfer-buffer-handle-set! gpu-transfer-buffer #f))

  (export map-gpu-transfer-buffer)
  (define map-gpu-transfer-buffer
    (case-lambda
      [(gpu-device gpu-transfer-buffer) (map-gpu-transfer-buffer gpu-device gpu-transfer-buffer #f)]
      [(gpu-device gpu-transfer-buffer cycle)
        (meta-cond
          [(= (optimize-level) 0)
            (unless (sdl3-gpu-device? gpu-device)
              (errorf 'map-gpu-transfer-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
            (unless (sdl3-gpu-device-handle gpu-device)
              (errorf 'map-gpu-transfer-buffer "~s is released" gpu-device))
            (unless (sdl3-gpu-transfer-buffer? gpu-transfer-buffer)
              (errorf 'map-gpu-transfer-buffer "expected (sdl3-gpu-transfer-buffer? gpu-transfer-buffer) but got ~s" gpu-transfer-buffer))
            (unless (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer)
              (errorf 'map-gpu-transfer-buffer "~s is released" gpu-transfer-buffer))
            (when (sdl3-gpu-transfer-buffer-mapped? gpu-transfer-buffer)
              (errorf 'map-gpu-transfer-buffer "~s is already mapped" gpu-transfer-buffer))
            (unless (boolean? cycle)
              (errorf 'map-gpu-transfer-buffer "expected (boolean? cycle) but got ~s" cycle))])
        (let ([result (SDL_MapGPUTransferBuffer (sdl3-gpu-device-handle gpu-device) (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer) (if cycle 1 0))])
          (when (zero? result) (error 'map-gpu-transfer-buffer "unable to map transfer buffer"))
          (sdl3-gpu-transfer-buffer-mapped?-set! gpu-transfer-buffer #t)
          result)]))

  (export unmap-gpu-transfer-buffer)
  (define (unmap-gpu-transfer-buffer gpu-device gpu-transfer-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-device? gpu-device)
          (errorf 'unmap-gpu-transfer-buffer "expected (sdl3-gpu-device? gpu-device) but got ~s" gpu-device))
        (unless (sdl3-gpu-device-handle gpu-device)
          (errorf 'unmap-gpu-transfer-buffer "~s is released" gpu-device))
        (unless (sdl3-gpu-transfer-buffer? gpu-transfer-buffer)
          (errorf 'unmap-gpu-transfer-buffer "expected (sdl3-gpu-transfer-buffer? gpu-transfer-buffer) but got ~s" gpu-transfer-buffer))
        (unless (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer)
          (errorf 'unmap-gpu-transfer-buffer "~s is released" gpu-transfer-buffer))
        (unless (sdl3-gpu-transfer-buffer-mapped? gpu-transfer-buffer)
          (errorf 'unmap-gpu-transfer-buffer "~s is not mapped" gpu-transfer-buffer))])
    (SDL_UnmapGPUTransferBuffer (sdl3-gpu-device-handle gpu-device) (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer))
    (sdl3-gpu-transfer-buffer-mapped?-set! gpu-transfer-buffer #f))

  (export begin-gpu-copy-pass)
  (define (begin-gpu-copy-pass gpu-command-buffer)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-command-buffer? gpu-command-buffer)
          (errorf 'begin-gpu-copy-pass "expected (sdl3-gpu-command-buffer? gpu-command-buffer) but got ~s" gpu-command-buffer))
        (unless (sdl3-gpu-command-buffer-handle gpu-command-buffer)
          (errorf 'begin-gpu-copy-pass "~s is submitted" gpu-command-buffer))])
    (make-sdl3-gpu-copy-pass (SDL_BeginGPUCopyPass (sdl3-gpu-command-buffer-handle gpu-command-buffer))))

  (export end-gpu-copy-pass)
  (define (end-gpu-copy-pass gpu-copy-pass)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (sdl3-gpu-copy-pass? gpu-copy-pass)
          (errorf 'end-gpu-copy-pass "expected (sdl3-gpu-copy-pass? gpu-copy-pass) but got ~s" gpu-copy-pass))])
    (SDL_EndGPUCopyPass (sdl3-gpu-copy-pass-handle gpu-copy-pass)))

  (export upload-to-gpu-buffer)
  (define (upload-to-gpu-buffer gpu-copy-pass gpu-transfer-buffer gpu-buffer . kwargs)
    (meta-cond
        [(= (optimize-level) 0)
          (unless (sdl3-gpu-copy-pass? gpu-copy-pass)
            (errorf 'upload-to-gpu-buffer "expected (sdl3-gpu-copy-pass? gpu-copy-pass) but got ~s" gpu-copy-pass))
          (unless (sdl3-gpu-transfer-buffer? gpu-transfer-buffer)
            (errorf 'upload-to-gpu-buffer "expected (sdl3-gpu-transfer-buffer? gpu-transfer-buffer) but got ~s" gpu-transfer-buffer))
          (unless (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer)
            (errorf 'upload-to-gpu-buffer "~s is released" gpu-transfer-buffer))
          (when (sdl3-gpu-transfer-buffer-mapped? gpu-transfer-buffer)
            (errorf 'upload-to-gpu-buffer "~s is mapped" gpu-transfer-buffer))
          (unless (sdl3-gpu-buffer? gpu-buffer)
            (errorf 'upload-to-gpu-buffer "expected (sdl3-gpu-buffer? gpu-buffer) but got ~s" gpu-buffer))
          (unless (sdl3-gpu-buffer-handle gpu-buffer)
            (errorf 'upload-to-gpu-buffer "~s is released" gpu-buffer))])
    (let ([src-offset (cond [(assq 'source-offset      kwargs) => cdr] [else #f])]
          [dst-offset (cond [(assq 'destination-offset kwargs) => cdr] [else #f])]
          [size       (cond [(assq 'size               kwargs) => cdr] [else #f])]
          [cycle      (cond [(assq 'cycle              kwargs) => cdr] [else #f])])
      (meta-cond
        [(= (optimize-level) 0)
          (when src-offset
            (unless (and (integer? src-offset) (exact? src-offset))
              (errorf 'upload-to-gpu-buffer "expected (and (integer? src-offset) (exact? src-offset)) but got ~s" src-offset))
            (unless (positive? src-offset)
              (errorf 'upload-to-gpu-buffer "expected (positive? src-offset) but got ~s" src-offset)))
          (when dst-offset
            (unless (and (integer? dst-offset) (exact? dst-offset))
              (errorf 'upload-to-gpu-buffer "expected (and (integer? dst-offset) (exact? dst-offset)) but got ~s" dst-offset))
            (unless (positive? dst-offset)
              (errorf 'upload-to-gpu-buffer "expected (positive? dst-offset) but got ~s" dst-offset)))
          (when size
            (unless (and (integer? size) (exact? size))
              (errorf 'upload-to-gpu-buffer "expected (and (integer? size) (exact? size)) but got ~s" size))
            (unless (zero? (mod size 4))
              (errorf 'upload-to-gpu-buffer "expected (zero? (mod size 4)) but got ~s" (mod size 4))))
          (unless (boolean? cycle)
            (errorf 'upload-to-gpu-buffer "expected (boolean? cycle) but got ~s" cycle))])
      (let ([src-offset (or src-offset 0)]
            [dst-offset (or dst-offset 0)]
            [size       (or size (min (- (sdl3-gpu-transfer-buffer-size gpu-transfer-buffer) dst-offset)
                                      (- (sdl3-gpu-buffer-size gpu-buffer) src-offset)))])
        (meta-cond
          [(= (optimize-level) 0)
            (unless (<= 0 size (- (sdl3-gpu-transfer-buffer-size gpu-transfer-buffer) dst-offset))
              (error 'upload-to-gpu-buffer "expected (<= 0 size (- (sdl3-gpu-transfer-buffer-size gpu-transfer-buffer) dst-offset))"))
            (unless (<= 0 size (- (sdl3-gpu-buffer-size gpu-buffer) src-offset))
              (error 'upload-to-gpu-buffer "expected (<= 0 size (- (sdl3-gpu-buffer-size gpu-buffer) src-offset))"))])
        (let ([src-fptr (ftype-calloc SDL_GPUTransferBufferLocation)]
              [dst-fptr (ftype-calloc SDL_GPUBufferRegion)])
          (ftype-set! SDL_GPUTransferBufferLocation (transfer_buffer) src-fptr (sdl3-gpu-transfer-buffer-handle gpu-transfer-buffer))
          (ftype-set! SDL_GPUTransferBufferLocation (offset)          src-fptr src-offset)
          (ftype-set! SDL_GPUBufferRegion           (buffer)          dst-fptr (sdl3-gpu-buffer-handle gpu-buffer))
          (ftype-set! SDL_GPUBufferRegion           (offset)          dst-fptr dst-offset)
          (ftype-set! SDL_GPUBufferRegion           (size)            dst-fptr size)
          (SDL_UploadToGPUBuffer (sdl3-gpu-copy-pass-handle gpu-copy-pass) src-fptr dst-fptr (if cycle 1 0))
          (ftype-free src-fptr)
          (ftype-free dst-fptr)))))

  (export poll-event?)
  (define (poll-event?) (= (SDL_PollEvent (ftype-null SDL_Event)) 1))

  (export poll-event!)
  (define (poll-event!)
    (let ([event-fptr (ftype-calloc SDL_Event)])
      (begin0 (and (= (SDL_PollEvent event-fptr) 1)
                (let ([event-type (ftype-ref SDL_Event (type) event-fptr)])
                  (cond [(equal? event-type SDL_EVENT_QUIT) '(quit)]
                        [else `(unknown ,event-type)])))
              (ftype-free event-fptr))))

  (export with-window)
  (define (with-window width height on-window)
    (define (err msg) (error 'with-window msg))
    (unless (and (procedure? on-window) (logbit? 3 (procedure-arity-mask on-window)))
      (err "expected on-window to be an arity 3 procedure"))
    (load-sdl3-shared-object)
    (when (zero? (SDL_Init SDL_INIT_VIDEO)) (err "unable to initialize sdl3"))
    (let ([window #f]
          [gpu-device #f]
          [window-claimed? #f])
      (parameterize ([release-stack void])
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
              (on-window window gpu-device
                (make-sdl3-texture-format
                  (SDL_GetGPUSwapchainTextureFormat
                    (sdl3-gpu-device-handle gpu-device)
                    (sdl3-window-handle window))))))
          (delay (begin ((release-stack))
                        (when window-claimed?
                          (SDL_ReleaseWindowFromGPUDevice (sdl3-gpu-device-handle gpu-device) (sdl3-window-handle window))
                          (set! window-claimed? #f))
                        (when (and gpu-device (sdl3-gpu-device-handle gpu-device))
                          (SDL_DestroyGPUDevice (sdl3-gpu-device-handle gpu-device))
                          (sdl3-gpu-device-handle-set! gpu-device #f)
                          (set! gpu-device #f))
                        (when (and window (sdl3-window-handle window))
                          (SDL_DestroyWindow (sdl3-window-handle window))
                          (sdl3-window-handle-set! window #f)
                          (set! window #f))
                        (SDL_Quit))))))))
