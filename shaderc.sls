#!chezscheme

(library (shaderc)
  (export compile-shader)

  (import (chezscheme)
          (shaderc ffi)
          (only (utilities) let*/critical-defer displayln)
          (only (ffi) ftype-null->false))

  (define stage-enum-set (make-enumeration '(vertex fragment)))

  (define (compile-shader stage source-name source)
    (unless (and (symbol? stage) (enum-set-member? stage stage-enum-set))
      (errorf 'compile-shader "expected stage to be 'vertex or 'fragment but got ~s" stage))
    (unless (or (string? source) (bytevector? source))
      (errorf 'compile-shader "expected source to be a string or a bytevector but got ~s" source))
    (unless (string? source-name)
      (errorf 'compile-shader "expected source-name to be a string but got ~s" source-name))
    (let ([source (if (bytevector? source) source (string->utf8 source))]
          [stage (if (symbol=? stage 'vertex) shaderc_glsl_vertex_shader shaderc_glsl_fragment_shader)])
      (let*/critical-defer ([compiler     (or (ftype-null->false (shaderc_compiler_initialize))
                                              (error 'compile-shader "unable to initialize compiler"))
                                          (when compiler (shaderc_compiler_release compiler))]
                            [options      (or (ftype-null->false (shaderc_compile_options_initialize))
                                              (error 'compile-shader "unable to initialize compiler options"))
                                          (when options (shaderc_compile_options_release options))])
        (shaderc_compile_options_set_warnings_as_errors options)
        (shaderc_compile_options_set_source_language    options shaderc_source_language_glsl)
        (shaderc_compile_options_set_target_env         options shaderc_target_env_vulkan shaderc_env_version_vulkan_1_3)
        (shaderc_compile_options_set_target_spirv       options shaderc_spirv_version_1_6)
        (let*/critical-defer ([compilation-result     (or (ftype-null->false
                                                            (shaderc_compile_into_spv
                                                              compiler
                                                              source
                                                              (bytevector-length source)
                                                              stage
                                                              source-name
                                                              "main"
                                                              options))
                                                          (error 'compile-shader "unable to generate a compilation result"))
                                                      (when compilation-result (shaderc_result_release compilation-result))])
          (if (equal? (shaderc_result_get_compilation_status compilation-result) shaderc_compilation_status_success)
              (let ([bv (make-immobile-bytevector (shaderc_result_get_length compilation-result) #x00)]
                    [bytes-fptr (make-ftype-pointer unsigned-8 (shaderc_result_get_bytes compilation-result))])
                (assert (positive? (bytevector-length bv)))
                (assert (zero? (mod (bytevector-length bv) 4)))
                (do ([i 0 (add1 i)])
                    ((>= i (bytevector-length bv))
                      (assert (= i (bytevector-length bv)))
                      bv)
                  (bytevector-u8-set! bv i (ftype-ref unsigned-8 () bytes-fptr i))))
              (error 'compile-shader (shaderc_result_get_error_message compilation-result)))))))

  (load-shaderc-shared-object))
