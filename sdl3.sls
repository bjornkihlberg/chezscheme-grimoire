#!chezscheme

(library (sdl3)
  (export)

  (import (chezscheme)
          (resource)
          (sdl3 ffi)
          (utilities)
          (ffi)
          (dbg))

  (define window/device (make-parameter #f))

  (export with-window)
  (define-syntax with-window
    (syntax-rules ()
      [(_ title width height body body* ...)
        (cond [(window/device) (error 'with-window "called within the context of existing window")]
              [else (let*/critical-defer ([(SDL_Init SDL_INIT_VIDEO)                    (SDL_Quit)]
                                          [window                                       (SDL_CreateWindow title width height SDL_WINDOW_VULKAN)
                                                                                        (SDL_DestroyWindow window)]
                                          [device                                       (SDL_CreateGPUDevice SDL_GPU_SHADERFORMAT_SPIRV 1 "vulkan")
                                                                                        (if (zero? (SDL_WaitForGPUIdle device))
                                                                                            (error 'with-window "unable to wait for gpu idle")
                                                                                            (SDL_DestroyGPUDevice device))]
                                          [(SDL_ClaimWindowForGPUDevice device window)  (SDL_ReleaseWindowFromGPUDevice device window)])
                      (parameterize ([window/device (cons window device)])
                        body body* ...))])]))

  (export poll-event!)
  (define (poll-event!)
    (use ([event-fptr (ftype-alloc SDL_Event)])
      (and (positive? (SDL_PollEvent event-fptr))
        (let ([event-type (ftype-ref SDL_Event (type) event-fptr)])
          (cond [(equal? event-type SDL_EVENT_QUIT) '(quit)]
                [else `(unknown ,event-type)])))))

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
                        [else (error 'gpu-buffer "gpu device has not been initialized")])))])

  (define attribute-enum-set (make-enumeration '(float vec2 vec3 vec4)))

  (define (attribute-size attribute)
    (case attribute
      [float  4]
      [vec2   8]
      [vec3  12]
      [vec4  16]
      [else (errorf 'attribute-size "expected (enum-set-member? attribute attribute-enum-set) but got ~s" attribute)]))

  (export (rename [make-gpu-buffer-description gpu-buffer-description])
          gpu-buffer-description?
          gpu-buffer-description-slot
          gpu-buffer-description-attributes
          gpu-buffer-description-pitch)
  (define-record-type gpu-buffer-description
    [fields slot attributes pitch]
    [protocol (lambda (new)
                (lambda (slot attribute . attributes)
                  (unless (fixnum? slot)        (errorf 'gpu-buffer-description "expected (fixnum? slot) but got ~s" slot))
                  (unless (fxnonnegative? slot) (errorf 'gpu-buffer-description "expected (fxnonnegative? slot) but got ~s" slot))
                  (for-each
                    (lambda (attribute) (unless (enum-set-member? attribute attribute-enum-set) (errorf 'gpu-buffer-description "expected (enum-set-member? attribute attribute-enum-set) but got ~s" attribute)))
                    (cons attribute attributes))
                  (new slot (cons attribute attributes) (fold-left (lambda (acc attribute) (+ acc (attribute-size attribute))) 0 (cons attribute attributes)))))])

  (export (rename [make-gpu-graphics-pipeline gpu-graphics-pipeline])
          gpu-graphics-pipeline?
          gpu-graphics-pipeline-handle
          gpu-graphics-pipeline-vertex-buffer-slot
          gpu-graphics-pipeline-instance-buffer-slot)
  (define-record-type gpu-graphics-pipeline
    [parent resource]
    [fields handle vertex-buffer-slot instance-buffer-slot]
    [protocol (lambda (new)
                (lambda (vertex-shader-code fragment-shader-code . kwargs)
                  (let ([window/device   (or (window/device) (error 'gpu-graphics-pipeline "gpu device has not been initialized"))]
                        [vertex-buffer-description   (cond [(assq 'vertex-buffer-description   kwargs) => cdr] [else (error 'gpu-graphics-pipeline "missing kwarg 'vertex-buffer-description")])]
                        [instance-buffer-description (cond [(assq 'instance-buffer-description kwargs) => cdr] [else #f])])
                    (unless (gpu-buffer-description? vertex-buffer-description) (errorf 'gpu-graphics-pipeline "expected (gpu-buffer-description? vertex-buffer-description) but got ~s" vertex-buffer-description))
                    (when instance-buffer-description (unless (gpu-buffer-description? instance-buffer-description) (errorf 'gpu-graphics-pipeline "expected (gpu-buffer-description? instance-buffer-description) but got ~s" instance-buffer-description)))
                    (let ([vertex-buffer-description-count (if instance-buffer-description 2 1)]
                          [vertex-attribute-count (+ (length (gpu-buffer-description-attributes vertex-buffer-description)) (if instance-buffer-description (length (gpu-buffer-description-attributes instance-buffer-description)) 0))])
                      (let*/critical-defer ([vertex-buffer-descriptions-fptr      (ftype-calloc vertex-buffer-description-count SDL_GPUVertexBufferDescription)
                                                                                  (ftype-free vertex-buffer-descriptions-fptr)]
                                            [vertex-attributes-fptr               (ftype-calloc vertex-attribute-count SDL_GPUVertexAttribute)
                                                                                  (ftype-free vertex-attributes-fptr)]
                                            [color-target-descriptions-fptr       (ftype-calloc 1 SDL_GPUColorTargetDescription)
                                                                                  (ftype-free color-target-descriptions-fptr)]
                                            [vertex-shader                        (let*/critical-defer ([create-info-fptr (ftype-calloc SDL_GPUShaderCreateInfo)
                                                                                                                          (ftype-free create-info-fptr)]
                                                                                                        [entry-point-fptr (ftype-string->char*/null "main")
                                                                                                                          (ftype-free entry-point-fptr)])
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (code_size)            create-info-fptr (bytevector-length vertex-shader-code))
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (code)                 create-info-fptr (make-ftype-pointer unsigned-8 (object->reference-address vertex-shader-code)))
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (entrypoint)           create-info-fptr entry-point-fptr)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (format)               create-info-fptr SDL_GPU_SHADERFORMAT_SPIRV)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (stage)                create-info-fptr SDL_GPU_SHADERSTAGE_VERTEX)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_samplers)         create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_storage_textures) create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_storage_buffers)  create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_uniform_buffers)  create-info-fptr 0)
                                                                                    (SDL_CreateGPUShader (cdr window/device) create-info-fptr))
                                                                                  (SDL_ReleaseGPUShader (cdr window/device) vertex-shader)]
                                            [fragment-shader                      (let*/critical-defer ([create-info-fptr (ftype-calloc SDL_GPUShaderCreateInfo)
                                                                                                                          (ftype-free create-info-fptr)]
                                                                                                        [entry-point-fptr (ftype-string->char*/null "main")
                                                                                                                          (ftype-free entry-point-fptr)])
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (code_size)            create-info-fptr (bytevector-length fragment-shader-code))
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (code)                 create-info-fptr (make-ftype-pointer unsigned-8 (object->reference-address fragment-shader-code)))
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (entrypoint)           create-info-fptr entry-point-fptr)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (format)               create-info-fptr SDL_GPU_SHADERFORMAT_SPIRV)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (stage)                create-info-fptr SDL_GPU_SHADERSTAGE_FRAGMENT)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_samplers)         create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_storage_textures) create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_storage_buffers)  create-info-fptr 0)
                                                                                    (ftype-set! SDL_GPUShaderCreateInfo (num_uniform_buffers)  create-info-fptr 0)
                                                                                    (SDL_CreateGPUShader (cdr window/device) create-info-fptr))
                                                                                  (SDL_ReleaseGPUShader (cdr window/device) fragment-shader)]
                                            [create-info-fptr                     (ftype-calloc SDL_GPUGraphicsPipelineCreateInfo)
                                                                                  (ftype-free create-info-fptr)])
                                  (ftype-set! SDL_GPUVertexBufferDescription (slot)       vertex-buffer-descriptions-fptr 0 (gpu-buffer-description-slot  vertex-buffer-description))
                                  (ftype-set! SDL_GPUVertexBufferDescription (pitch)      vertex-buffer-descriptions-fptr 0 (gpu-buffer-description-pitch vertex-buffer-description))
                                  (ftype-set! SDL_GPUVertexBufferDescription (input_rate) vertex-buffer-descriptions-fptr 0 SDL_GPU_VERTEXINPUTRATE_VERTEX)
                                  (when instance-buffer-description
                                    (ftype-set! SDL_GPUVertexBufferDescription (slot)       vertex-buffer-descriptions-fptr 1 (gpu-buffer-description-slot  instance-buffer-description))
                                    (ftype-set! SDL_GPUVertexBufferDescription (pitch)      vertex-buffer-descriptions-fptr 1 (gpu-buffer-description-pitch instance-buffer-description))
                                    (ftype-set! SDL_GPUVertexBufferDescription (input_rate) vertex-buffer-descriptions-fptr 1 SDL_GPU_VERTEXINPUTRATE_INSTANCE))
                                  (do ([i 0 (add1 i)]
                                      [attributes (gpu-buffer-description-attributes vertex-buffer-description) (cdr attributes)]
                                      [offset 0 (+ offset (attribute-size (car attributes)))])
                                      ((null? attributes)
                                        (when instance-buffer-description
                                          (do ([i i (add1 i)]
                                              [attributes (gpu-buffer-description-attributes instance-buffer-description) (cdr attributes)]
                                              [offset 0 (+ offset (attribute-size (car attributes)))])
                                              ((null? attributes) (assert (= i vertex-attribute-count)))
                                            (ftype-set! SDL_GPUVertexAttribute (location)    vertex-attributes-fptr i i)
                                            (ftype-set! SDL_GPUVertexAttribute (buffer_slot) vertex-attributes-fptr i (gpu-buffer-description-slot instance-buffer-description))
                                            (ftype-set! SDL_GPUVertexAttribute (offset)      vertex-attributes-fptr i offset)
                                            (ftype-set! SDL_GPUVertexAttribute (format)      vertex-attributes-fptr i
                                              (case (car attributes)
                                                [float SDL_GPU_VERTEXELEMENTFORMAT_FLOAT]
                                                [vec2  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2]
                                                [vec3  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3]
                                                [vec4  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4]
                                                [else (assert-unreachable)])))))
                                    (ftype-set! SDL_GPUVertexAttribute (location)    vertex-attributes-fptr i i)
                                    (ftype-set! SDL_GPUVertexAttribute (buffer_slot) vertex-attributes-fptr i (gpu-buffer-description-slot vertex-buffer-description))
                                    (ftype-set! SDL_GPUVertexAttribute (offset)      vertex-attributes-fptr i offset)
                                    (ftype-set! SDL_GPUVertexAttribute (format)      vertex-attributes-fptr i
                                      (case (car attributes)
                                        [float SDL_GPU_VERTEXELEMENTFORMAT_FLOAT]
                                        [vec2  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2]
                                        [vec3  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3]
                                        [vec4  SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4]
                                        [else (assert-unreachable)])))
                                  (ftype-set! SDL_GPUColorTargetDescription (format)                              color-target-descriptions-fptr 0 (SDL_GetGPUSwapchainTextureFormat (cdr window/device) (car window/device)))
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state src_color_blendfactor)   color-target-descriptions-fptr 0 SDL_GPU_BLENDFACTOR_SRC_ALPHA)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state dst_color_blendfactor)   color-target-descriptions-fptr 0 SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state color_blend_op)          color-target-descriptions-fptr 0 SDL_GPU_BLENDOP_ADD)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state src_alpha_blendfactor)   color-target-descriptions-fptr 0 SDL_GPU_BLENDFACTOR_ONE)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state dst_alpha_blendfactor)   color-target-descriptions-fptr 0 SDL_GPU_BLENDFACTOR_ZERO)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state alpha_blend_op)          color-target-descriptions-fptr 0 SDL_GPU_BLENDOP_ADD)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state color_write_mask r)      color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state color_write_mask g)      color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state color_write_mask b)      color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state color_write_mask a)      color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state enable_blend)            color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUColorTargetDescription (blend_state enable_color_write_mask) color-target-descriptions-fptr 0 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (vertex_shader)                                         create-info-fptr vertex-shader)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (fragment_shader)                                       create-info-fptr fragment-shader)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (vertex_input_state vertex_buffer_descriptions)         create-info-fptr vertex-buffer-descriptions-fptr)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (vertex_input_state num_vertex_buffers)                 create-info-fptr vertex-buffer-description-count)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (vertex_input_state vertex_attributes)                  create-info-fptr vertex-attributes-fptr)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (vertex_input_state num_vertex_attributes)              create-info-fptr vertex-attribute-count)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (primitive_type)                                        create-info-fptr SDL_GPU_PRIMITIVETYPE_TRIANGLELIST)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state fill_mode)                            create-info-fptr SDL_GPU_FILLMODE_FILL)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state cull_mode)                            create-info-fptr SDL_GPU_CULLMODE_NONE)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state front_face)                           create-info-fptr SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state depth_bias_constant_factor)           create-info-fptr 0.0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state depth_bias_clamp)                     create-info-fptr 1.0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state enable_depth_bias)                    create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (rasterizer_state enable_depth_clip)                    create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (multisample_state sample_count)                        create-info-fptr SDL_GPU_SAMPLECOUNT_1)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (multisample_state enable_alpha_to_coverage)            create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state compare_op)                        create-info-fptr SDL_GPU_COMPAREOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state back_stencil_state fail_op)        create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state back_stencil_state pass_op)        create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state back_stencil_state depth_fail_op)  create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state back_stencil_state compare_op)     create-info-fptr SDL_GPU_COMPAREOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state front_stencil_state fail_op)       create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state front_stencil_state pass_op)       create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state front_stencil_state depth_fail_op) create-info-fptr SDL_GPU_STENCILOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state front_stencil_state compare_op)    create-info-fptr SDL_GPU_COMPAREOP_INVALID)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state compare_mask)                      create-info-fptr #b00000000)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state write_mask)                        create-info-fptr #b00000000)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state enable_depth_test)                 create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state enable_depth_write)                create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (depth_stencil_state enable_stencil_test)               create-info-fptr 0)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (target_info color_target_descriptions)                 create-info-fptr color-target-descriptions-fptr)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (target_info num_color_targets)                         create-info-fptr 1)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (target_info depth_stencil_format)                      create-info-fptr SDL_GPU_TEXTUREFORMAT_D32_FLOAT)
                                  (ftype-set! SDL_GPUGraphicsPipelineCreateInfo (target_info has_depth_stencil_target)                  create-info-fptr 0)
                                  (let ([handle (or (ftype-null->false (SDL_CreateGPUGraphicsPipeline (cdr window/device) create-info-fptr))
                                                    (error 'gpu-graphics-pipeline "unable to create gpu graphics pipeline"))])
                                    ((new (delay (SDL_ReleaseGPUGraphicsPipeline (cdr window/device) handle)))
                                      handle
                                      (gpu-buffer-description-slot vertex-buffer-description)
                                      (and instance-buffer-description (gpu-buffer-description-slot instance-buffer-description)))))))))]
    [opaque #t])

  (export (rename [make-gpu-transfer-buffer gpu-transfer-buffer])
          gpu-transfer-buffer?
          gpu-transfer-buffer-handle
          gpu-transfer-buffer-size
          gpu-transfer-buffer-usage)
  (define-record-type gpu-transfer-buffer
    [parent resource]
    [fields handle size usage]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(size) (make 'upload size)]
                    [(usage size)
                      (unless (fixnum? size) (errorf 'gpu-transfer-buffer "expected (fixnum? size) but got ~s" size))
                      (unless (fxpositive? size) (errorf 'gpu-transfer-buffer "expected (fxpositive? size) but got ~s" size))
                      (unless (memq usage '(download upload)) (errorf 'gpu-transfer-buffer "expected (memq usage '(download upload)) but got ~s" usage))
                      (let ([window/device (or (window/device) (error 'gpu-transfer-buffer "gpu device has not been initialized"))])
                        (let*/critical-defer ([create-info-fptr (ftype-calloc SDL_GPUTransferBufferCreateInfo)
                                                                (ftype-free create-info-fptr)])
                          (ftype-set! SDL_GPUTransferBufferCreateInfo (size)  create-info-fptr size)
                          (ftype-set! SDL_GPUTransferBufferCreateInfo (usage) create-info-fptr
                            (case usage
                              [upload   SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD]
                              [download SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD]
                              [else (assert-unreachable)]))
                          (let ([handle (or (ftype-null->false (SDL_CreateGPUTransferBuffer (cdr window/device) create-info-fptr))
                                            (error 'gpu-transfer-buffer "unable to create gpu transfer buffer"))])
                            ((new (delay (SDL_ReleaseGPUTransferBuffer (cdr window/device) handle))) handle size usage))))])))])

  (export with-transfer-buffer-mapping)
  (define (with-transfer-buffer-mapping buffer f)
    (unless (gpu-transfer-buffer? buffer) (errorf 'with-transfer-buffer-mapping "expected (gpu-transfer-buffer? buffer) but got ~s" buffer))
    (let ([window/device (or (window/device) (error 'gpu-transfer-buffer "gpu device has not been initialized"))])
      (let*/critical-defer ([ptr  (SDL_MapGPUTransferBuffer   (cdr window/device) (gpu-transfer-buffer-handle buffer) 0)
                                  (SDL_UnmapGPUTransferBuffer (cdr window/device) (gpu-transfer-buffer-handle buffer))])
        (if (zero? ptr)
            (error 'with-transfer-buffer-mapping "unable to map transfer buffer")
            (f ptr)))))

  (define current-command-buffer (make-parameter #f))

  (export with-async-command-buffer)
  (define-syntax with-async-command-buffer
    (syntax-rules ()
      [(_ body body* ...)
        (if (current-command-buffer)
            (error 'with-async-command-buffer "cannot be invoked within the context of an existing command buffer")
            (let ([device (cdr (or (window/device) (error 'with-async-command-buffer "gpu device has not been initialized")))])
              (let/defer ([command-buffer (or (ftype-null->false (SDL_AcquireGPUCommandBuffer device))
                                              (error 'with-async-command-buffer "unable to acquire gpu command buffer"))
                                          (and  (zero? (SDL_SubmitGPUCommandBuffer command-buffer))
                                                (error 'with-async-command-buffer "unable to submit gpu command buffer"))])
                (parameterize ([current-command-buffer command-buffer])
                  body body* ...))))]))

  (export with-command-buffer/fence)
  (define-syntax with-command-buffer/fence
    (syntax-rules ()
      [(_ body body* ...)
        (if (current-command-buffer)
            (error 'with-command-buffer/fence "cannot be invoked within the context of an existing command buffer")
            (let ([device (cdr (or (window/device) (error 'with-command-buffer/fence "gpu device has not been initialized")))])
              (parameterize ([current-command-buffer  (or (ftype-null->false (SDL_AcquireGPUCommandBuffer device))
                                                          (error 'with-command-buffer/fence "unable to acquire gpu command buffer"))])
                  body body* ...
                  (let ([boxed-handle (box  (or (ftype-null->false (SDL_SubmitGPUCommandBufferAndAcquireFence (current-command-buffer)))
                                                (error 'with-command-buffer/fence "unable to submit gpu command buffer and acquire fence")))])
                    (make-gpu-fence (delay (let ([handle (unbox boxed-handle)]) (when handle (set-box! boxed-handle #f) (SDL_ReleaseGPUFence (cdr (assert (window/device))) handle))))
                                    boxed-handle)))))]))

  (export gpu-fence?)
  (define-record-type gpu-fence
    [parent resource]
    [fields boxed-handle]
    [opaque #t])

  (export await-all-gpu-fences)
  (define (await-all-gpu-fences fence . fences)
    (for-each
      (lambda (fence) (unless (gpu-fence? fence) (errorf 'await-all-gpu-fences "expected (gpu-fence? fence) but got ~s" fence)))
      (cons fence fences))
    (let ([device (cdr (or (window/device) (error 'await-all-gpu-fences "gpu device has not been initialized")))])
      (let*  ([handles (map (lambda (fence) (or (unbox (gpu-fence-boxed-handle fence)) (errorf 'await-all-gpu-fences "~s is released" fence))) (cons fence fences))]
              [n (length handles)])
        (use ([fences-fptr (ftype-alloc n SDL_GPUFence*)])
          (do ([i 0 (add1 i)] [handles handles (cdr handles)])
              ((null? handles)
                (assert (= i n))
                (when (zero? (SDL_WaitForGPUFences device 1 fences-fptr n)) (error 'await-all-gpu-fences "unable to await gpu fences")))
            (ftype-set! SDL_GPUFence* () fences-fptr i (car handles)))))))

  (define current-copy-pass (make-parameter #f))

  (export with-copy-pass)
  (define-syntax with-copy-pass
    (syntax-rules ()
      [(_ body body* ...)
        (if (current-copy-pass)
            (error 'with-copy-pass "cannot be invoked within the context of an existing copy pass")
            (let ([command-buffer (or (current-command-buffer) (error 'with-copy-pass "no gpu command buffer context"))])
              (let/defer ([copy-pass  (SDL_BeginGPUCopyPass command-buffer)
                                      (SDL_EndGPUCopyPass copy-pass)])
                (parameterize ([current-copy-pass copy-pass])
                  body body* ...))))]))

  (export upload-to-gpu-buffer)
  (define/kwargs (upload-to-gpu-buffer transfer-buffer buffer
                    [#:source-offset src-offset 0]
                    [#:destination-offset dst-offset 0]
                    [#:size size #f])
    (unless (gpu-transfer-buffer? transfer-buffer) (errorf 'upload-to-gpu-buffer "expected (gpu-transfer-buffer? transfer-buffer) but got ~s" transfer-buffer))
    (unless (gpu-buffer? buffer) (errorf 'upload-to-gpu-buffer "expected (gpu-buffer? buffer) but got ~s" buffer))
    (unless (and (integer? src-offset) (exact? src-offset)) (errorf 'upload-to-gpu-buffer "expected (and (integer? src-offset) (exact? src-offset)) but got ~s" src-offset))
    (unless (<= 0 src-offset (sub1 (gpu-transfer-buffer-size transfer-buffer))) (error 'upload-to-gpu-buffer "expected (<= 0 src-offset (sub1 (gpu-transfer-buffer-size transfer-buffer)))"))
    (unless (and (integer? dst-offset) (exact? dst-offset)) (errorf 'upload-to-gpu-buffer "expected (and (integer? dst-offset) (exact? dst-offset)) but got ~s" dst-offset))
    (unless (<= 0 dst-offset (sub1 (gpu-buffer-size buffer))) (error 'upload-to-gpu-buffer "expected (<= 0 dst-offset (sub1 (gpu-buffer-size buffer)))"))
    (let ([size (or size (min (- (gpu-transfer-buffer-size transfer-buffer) src-offset) (- (gpu-buffer-size buffer) dst-offset)))]
          [copy-pass (or (current-copy-pass) (error 'upload-to-gpu-buffer "missing copy pass context"))])
      (unless (and (integer? size) (exact? size) (positive? size)) (errorf 'upload-to-gpu-buffer "expected (and (integer? size) (exact? size) (positive? size)) but got ~s" size))
      (unless (<= (+ size src-offset) (gpu-transfer-buffer-size transfer-buffer)) (error 'upload-to-gpu-buffer "expected (<= (+ size src-offset) (gpu-transfer-buffer-size transfer-buffer))"))
      (unless (<= (+ size dst-offset) (gpu-buffer-size buffer)) (error 'upload-to-gpu-buffer "expected (<= (+ size dst-offset) (gpu-buffer-size buffer))"))
      (use ([src-fptr (ftype-calloc SDL_GPUTransferBufferLocation)]
            [dst-fptr (ftype-calloc SDL_GPUBufferRegion)])
        (ftype-set! SDL_GPUTransferBufferLocation (transfer_buffer) src-fptr (gpu-transfer-buffer-handle transfer-buffer))
        (ftype-set! SDL_GPUTransferBufferLocation (offset)          src-fptr src-offset)
        (ftype-set! SDL_GPUBufferRegion (buffer) dst-fptr (gpu-buffer-handle buffer))
        (ftype-set! SDL_GPUBufferRegion (offset) dst-fptr dst-offset)
        (ftype-set! SDL_GPUBufferRegion (size)   dst-fptr size)
        (SDL_UploadToGPUBuffer copy-pass src-fptr dst-fptr 0))))

  (load-sdl3-shared-object)

  (record-writer (record-type-descriptor gpu-buffer)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#<gpu-buffer ")
      (wr (gpu-buffer-type r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (gpu-buffer-size r) textual-output-port)
      (put-char textual-output-port #\>)))

  (record-writer (record-type-descriptor gpu-transfer-buffer)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#<gpu-transfer-buffer ")
      (wr (gpu-transfer-buffer-usage r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (gpu-transfer-buffer-size r) textual-output-port)
      (put-char textual-output-port #\>))))
