#!chezscheme

(library (shaderc)
  (export load-shaderc-shared-object
          compile-shader)

  (import (chezscheme)
          (shaderc ffi))

  (define (compile-shader stage source-name source)
    (unless (memq stage '(vertex fragment))
      (assertion-violationf
        'compile-shader
        "expected stage to be 'vertex or 'fragment but got ~s"
        stage))
    (unless (or (string? source) (bytevector? source))
      (assertion-violationf
        'compile-shader
        "expected source to be a string or a bytevector but got ~s"
        source))
    (unless (string? source-name)
      (assertion-violationf
        'compile-shader
        "expected source-name to be a string but got ~s"
        source-name))
    (let ([source (if (bytevector? source) source (string->utf8 source))]
          [stage (if (symbol=? stage 'vertex) shaderc_glsl_vertex_shader shaderc_glsl_fragment_shader)]
          [compiler #f]
          [options #f])
      (dynamic-wind (lambda ()
                      (unless compiler
                        (set! compiler (shaderc_compiler_initialize))
                        (when (ftype-pointer-null? compiler) (assertion-violation 'compile-shader "unable to initialize compiler")))
                      (unless options
                        (set! options (shaderc_compile_options_initialize))
                        (when (ftype-pointer-null? options) (assertion-violation 'compile-shader "unable to initialize compiler options"))))
                    (lambda ()
                      (shaderc_compile_options_set_warnings_as_errors options)
                      (shaderc_compile_options_set_source_language    options shaderc_source_language_glsl)
                      (shaderc_compile_options_set_target_env         options shaderc_target_env_vulkan shaderc_env_version_vulkan_1_3)
                      (shaderc_compile_options_set_target_spirv       options shaderc_spirv_version_1_6)
                      (let ([compilation-result #f])
                        (dynamic-wind (lambda ()
                                        (unless compilation-result
                                          (set! compilation-result
                                            (shaderc_compile_into_spv compiler
                                                                      source
                                                                      (bytevector-length source)
                                                                      stage
                                                                      source-name
                                                                      "main"
                                                                      options))
                                          (when (ftype-pointer-null? compilation-result)
                                            (assertion-violation
                                              'compile-shader
                                              "unable to generate a compilation result"))))
                                      (lambda ()
                                        (if (equal? (shaderc_result_get_compilation_status compilation-result) shaderc_compilation_status_success)
                                            (let ([bv (make-bytevector (shaderc_result_get_length compilation-result) #x00)]
                                                  [bytes-fptr (make-ftype-pointer unsigned-8 (shaderc_result_get_bytes compilation-result))])
                                              (assert (positive? (bytevector-length bv)))
                                              (assert (zero? (mod (bytevector-length bv) 4)))
                                              (lock-object bv)
                                              (do ([i 0 (add1 i)])
                                                  ((>= i (bytevector-length bv))
                                                    (assert (= i (bytevector-length bv)))
                                                    (unlock-object bv)
                                                    bv)
                                                (bytevector-u8-set! bv i (ftype-ref unsigned-8 () bytes-fptr i))))
                                            (assertion-violation
                                              'compile-shader
                                              (shaderc_result_get_error_message compilation-result))))
                                      (lambda ()
                                        (when compilation-result
                                          (shaderc_result_release compilation-result)
                                          (set! compilation-result #f))))))
                    (lambda ()
                      (when compiler
                        (shaderc_compiler_release compiler)
                        (set! compiler #f))
                      (when options
                        (shaderc_compile_options_release options)
                        (set! options #f)))))))
