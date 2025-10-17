#!chezscheme

(library (shaderc ffi)
  (export load-shaderc-shared-object
          shaderc_compiler_t
          shaderc_compile_options_t
          shaderc_compilation_result_t

          shaderc_shader_kind
          shaderc_glsl_vertex_shader
          shaderc_glsl_fragment_shader

          shaderc_compilation_status
          shaderc_compilation_status_success
          shaderc_compilation_status_invalid_stage
          shaderc_compilation_status_compilation_error
          shaderc_compilation_status_internal_error
          shaderc_compilation_status_null_result_object
          shaderc_compilation_status_invalid_assembly
          shaderc_compilation_status_validation_error
          shaderc_compilation_status_transformation_error
          shaderc_compilation_status_configuration_error

          shaderc_compile_into_spv
          shaderc_result_release
          shaderc_result_get_compilation_status
          shaderc_result_get_error_message
          shaderc_result_get_length
          shaderc_result_get_bytes
          shaderc_compiler_initialize
          shaderc_compiler_release
          shaderc_compile_options_initialize
          shaderc_compile_options_release)

  (import (chezscheme)
          (only (ffi)
            define-foreign-procedure
            define-ftype-enum
            #; bool))

  (define-ftype-enum shaderc_shader_kind unsigned-32
    [shaderc_glsl_vertex_shader]
    [shaderc_glsl_fragment_shader])

  ; Indicate the status of a compilation.
  (define-ftype-enum shaderc_compilation_status unsigned-32
    [shaderc_compilation_status_success              0]
    [shaderc_compilation_status_invalid_stage        1]
    [shaderc_compilation_status_compilation_error    2]
    [shaderc_compilation_status_internal_error       3]
    [shaderc_compilation_status_null_result_object   4]
    [shaderc_compilation_status_invalid_assembly     5]
    [shaderc_compilation_status_validation_error     6]
    [shaderc_compilation_status_transformation_error 7]
    [shaderc_compilation_status_configuration_error  8])

  ; An opaque handle to an object that manages all compiler state.
  ; typedef struct shaderc_compiler* shaderc_compiler_t
  (define-ftype shaderc_compiler              (struct))
  (define-ftype shaderc_compiler_t            (* shaderc_compiler))

  ; An opaque handle to an object that manages options to a single compilation result.
  ; typedef struct shaderc_compile_options* shaderc_compile_options_t
  (define-ftype shaderc_compile_options       (struct))
  (define-ftype shaderc_compile_options_t     (* shaderc_compile_options))

  ; An opaque handle to the results of a call to any shaderc_compile_into_*() function.
  ; typedef struct shaderc_compilation_result* shaderc_compilation_result_t;
  (define-ftype shaderc_compilation_result    (struct))
  (define-ftype shaderc_compilation_result_t  (* shaderc_compilation_result))

  #|
    Takes a GLSL source string and the associated shader kind, input file
    name, compiles it according to the given additional_options. If the shader
    kind is not set to a specified kind, but shaderc_glslc_infer_from_source,
    the compiler will try to deduce the shader kind from the source
    string and a failure in deducing will generate an error. Currently only
    #pragma annotation is supported. If the shader kind is set to one of the
    default shader kinds, the compiler will fall back to the default shader
    kind in case it failed to deduce the shader kind from source string.
    The input_file_name is a null-termintated string. It is used as a tag to
    identify the source string in cases like emitting error messages. It
    doesn't have to be a 'file name'.
    The source string will be compiled into SPIR-V binary and a
    shaderc_compilation_result will be returned to hold the results.
    The entry_point_name null-terminated string defines the name of the entry
    point to associate with this GLSL source. If the additional_options
    parameter is not null, then the compilation is modified by any options
    present.  May be safely called from multiple threads without explicit
    synchronization. If there was failure in allocating the compiler object,
    null will be returned.
  |#
  ; shaderc_compilation_result_t shaderc_compile_into_spv(
  ;    shaderc_compiler_t        compiler
  ;   ,char*                     source_text
  ;   ,size_t                    source_text_size
  ;   ,shaderc_shader_kind       shader_kind
  ;   ,char*                     input_file_name
  ;   ,char*                     entry_point_name
  ;   ,shaderc_compile_options_t additional_options)
  (define-foreign-procedure shaderc_compile_into_spv (shaderc_compiler_t u8* size_t shaderc_shader_kind string string shaderc_compile_options_t) shaderc_compilation_result_t)

  #|
    Releases the resources held by the result object. It is invalid to use the
    result object for any further operations.
  |#
  ; void shaderc_result_release(shaderc_compilation_result_t result)
  (define-foreign-procedure shaderc_result_release (shaderc_compilation_result_t) void)

  #|
    Returns the compilation status, indicating whether the compilation succeeded,
    or failed due to some reasons, like invalid shader stage or compilation errors.
  |#
  ; shaderc_compilation_status shaderc_result_get_compilation_status(shaderc_compilation_result_t)
  (define-foreign-procedure shaderc_result_get_compilation_status (shaderc_compilation_result_t) shaderc_compilation_status)

  #|
    Returns a null-terminated string that contains any error messages generated during the compilation.
  |#
  ; char* shaderc_result_get_error_message(shaderc_compilation_result_t result);
  (define-foreign-procedure shaderc_result_get_error_message (shaderc_compilation_result_t) string)

  #|
    Returns the number of bytes of the compilation output data in a result object.
  |#
  ; size_t shaderc_result_get_length(shaderc_compilation_result_t result)
  (define-foreign-procedure shaderc_result_get_length (shaderc_compilation_result_t) size_t)

  #|
    Returns a pointer to the start of the compilation output data bytes, either
    SPIR-V binary or char string. When the source string is compiled into SPIR-V
    binary, this is guaranteed to be castable to a uint32_t*. If the result
    contains assembly text or preprocessed source text, the pointer will point to
    the resulting array of characters.
  |#
  ; char* shaderc_result_get_bytes(const shaderc_compilation_result_t result)
  (define-foreign-procedure shaderc_result_get_bytes (shaderc_compilation_result_t) void*)

  #|
    Returns a shaderc_compiler_t that can be used to compile modules.
    A return of NULL indicates that there was an error initializing the compiler.
    Any function operating on shaderc_compiler_t must offer the basic
    thread-safety guarantee.
    [http://herbsutter.com/2014/01/13/gotw-95-solution-thread-safety-and-synchronization/]
    That is: concurrent invocation of these functions on DIFFERENT objects needs
    no synchronization; concurrent invocation of these functions on the SAME
    object requires synchronization IF AND ONLY IF some of them take a non-const
    argument.
  |#
  ; shaderc_compiler_t shaderc_compiler_initialize()
  (define-foreign-procedure shaderc_compiler_initialize () shaderc_compiler_t)

  #|
    Releases the resources held by the shaderc_compiler_t. After this call it is invalid
    to make any future calls to functions involving this shaderc_compiler_t.
  |#
  ; void shaderc_compiler_release(shaderc_compiler_t)
  (define-foreign-procedure shaderc_compiler_release (shaderc_compiler_t) void)

  #|
    Returns a default-initialized shaderc_compile_options_t that can be used to modify the
    functionality of a compiled module. A return of NULL indicates that there was an error
    initializing the options. Any function operating on shaderc_compile_options_t must offer
    the basic thread-safety guarantee.
  |#
  ; shaderc_compile_options_t shaderc_compile_options_initialize()
  (define-foreign-procedure shaderc_compile_options_initialize () shaderc_compile_options_t)

  #|
    Releases the compilation options. It is invalid to use the given shaderc_compile_options_t
    object in any future calls. It is safe to pass NULL to this function, and doing such will
    have no effect.
  |#
  ; void shaderc_compile_options_release(shaderc_compile_options_t options)
  (define-foreign-procedure shaderc_compile_options_release (shaderc_compile_options_t) void)

  (define (load-shaderc-shared-object)
    (load-shared-object "libshaderc_shared.so")
    (assert (foreign-entry? "shaderc_compile_into_spv"))
    (assert (foreign-entry? "shaderc_result_release"))
    (assert (foreign-entry? "shaderc_result_get_compilation_status"))
    (assert (foreign-entry? "shaderc_result_get_error_message"))
    (assert (foreign-entry? "shaderc_result_get_length"))
    (assert (foreign-entry? "shaderc_result_get_bytes"))
    (assert (foreign-entry? "shaderc_compiler_initialize"))
    (assert (foreign-entry? "shaderc_compiler_release"))
    (assert (foreign-entry? "shaderc_compile_options_initialize"))
    (assert (foreign-entry? "shaderc_compile_options_release"))))
