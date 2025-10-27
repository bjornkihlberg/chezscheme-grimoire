#!chezscheme

(library (sdl3 ffi)
  (export load-sdl3-shared-object

          SDL_Init
          SDL_Quit
          SDL_CreateWindow
          SDL_DestroyWindow
          SDL_PollEvent
          SDL_SetWindowRelativeMouseMode
          SDL_WarpMouseInWindow
          SDL_GetError
          SDL_GetTicks
          SDL_CreateGPUDevice
          SDL_DestroyGPUDevice
          SDL_WaitForGPUIdle
          SDL_ClaimWindowForGPUDevice
          SDL_ReleaseWindowFromGPUDevice
          SDL_GetWindowSizeInPixels
          SDL_AcquireGPUCommandBuffer
          SDL_SubmitGPUCommandBuffer
          SDL_SubmitGPUCommandBufferAndAcquireFence
          SDL_WaitForGPUFences
          SDL_ReleaseGPUFence
          SDL_WaitAndAcquireGPUSwapchainTexture
          SDL_BeginGPURenderPass
          SDL_EndGPURenderPass
          SDL_GetGPUSwapchainTextureFormat
          SDL_CreateGPUShader
          SDL_ReleaseGPUShader
          SDL_CreateGPUGraphicsPipeline
          SDL_ReleaseGPUGraphicsPipeline
          SDL_BindGPUGraphicsPipeline
          SDL_CreateGPUBuffer
          SDL_ReleaseGPUBuffer
          SDL_CreateGPUTransferBuffer
          SDL_ReleaseGPUTransferBuffer
          SDL_MapGPUTransferBuffer
          SDL_UnmapGPUTransferBuffer
          SDL_BeginGPUCopyPass
          SDL_EndGPUCopyPass
          SDL_UploadToGPUBuffer
          SDL_BindGPUVertexBuffers
          SDL_BindGPUIndexBuffer
          SDL_DrawGPUPrimitives
          SDL_DrawGPUIndexedPrimitives
          SDL_DrawGPUIndexedPrimitivesIndirect
          SDL_PushGPUVertexUniformData
          SDL_CreateGPUTexture
          SDL_ReleaseGPUTexture
          SDL_UploadToGPUTexture
          SDL_CreateGPUSampler
          SDL_ReleaseGPUSampler
          SDL_BindGPUFragmentSamplers
          SDL_GenerateMipmapsForGPUTexture

          SDL_GPUFence*
          SDL_GPUTexture*

          SDL_Window
          SDL_GPUDevice
          SDL_GPUCommandBuffer
          SDL_GPUFence
          SDL_GPUTexture
          SDL_GPURenderPass
          SDL_GPUShader
          SDL_GPUGraphicsPipeline
          SDL_GPUBuffer
          SDL_GPUTransferBuffer
          SDL_GPUCopyPass
          SDL_GPUSampler
          SDL_WindowID
          SDL_KeyboardID
          SDL_MouseID
          SDL_MouseButtonFlags
          SDL_Scancode
          SDL_Keycode
          SDL_Keymod
          SDL_KeyboardEvent
          SDL_MouseMotionEvent
          SDL_MouseButtonEvent
          SDL_MouseWheelEvent
          SDL_Event
          SDL_FColor
          SDL_GPUColorTargetInfo
          SDL_GPUDepthStencilTargetInfo
          SDL_PropertiesID
          SDL_GPUShaderCreateInfo
          SDL_GPUStencilOpState
          SDL_GPUDepthStencilState
          SDL_GPUColorComponentFlags
          SDL_GPUColorTargetBlendState
          SDL_GPUColorTargetDescription
          SDL_GPUGraphicsPipelineTargetInfo
          SDL_GPURasterizerState
          SDL_GPUMultisampleState
          SDL_GPUVertexAttribute
          SDL_GPUVertexBufferDescription
          SDL_GPUVertexInputState
          SDL_GPUGraphicsPipelineCreateInfo
          SDL_GPUBufferUsageFlags
          SDL_GPUBufferCreateInfo
          SDL_GPUTransferBufferCreateInfo
          SDL_GPUBufferRegion
          SDL_GPUTransferBufferLocation
          SDL_GPUBufferBinding
          SDL_GPUTextureUsageFlags
          SDL_GPUTextureCreateInfo
          SDL_GPUTextureRegion
          SDL_GPUTextureTransferInfo
          SDL_GPUSamplerCreateInfo
          SDL_GPUTextureSamplerBinding

          SDL_GPUShaderFormat
          SDL_GPU_SHADERFORMAT_SPIRV

          SDL_EventType
          SDL_EVENT_QUIT
          SDL_EVENT_TERMINATING
          SDL_EVENT_LOW_MEMORY
          SDL_EVENT_WILL_ENTER_BACKGROUND
          SDL_EVENT_DID_ENTER_BACKGROUND
          SDL_EVENT_WILL_ENTER_FOREGROUND
          SDL_EVENT_DID_ENTER_FOREGROUND
          SDL_EVENT_LOCALE_CHANGED
          SDL_EVENT_SYSTEM_THEME_CHANGED
          SDL_EVENT_DISPLAY_ORIENTATION
          SDL_EVENT_DISPLAY_ADDED
          SDL_EVENT_DISPLAY_REMOVED
          SDL_EVENT_DISPLAY_MOVED
          SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED
          SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED
          SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED
          SDL_EVENT_DISPLAY_FIRST
          SDL_EVENT_DISPLAY_LAST
          SDL_EVENT_WINDOW_SHOWN
          SDL_EVENT_WINDOW_HIDDEN
          SDL_EVENT_WINDOW_EXPOSED
          SDL_EVENT_WINDOW_MOVED
          SDL_EVENT_WINDOW_RESIZED
          SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED
          SDL_EVENT_WINDOW_METAL_VIEW_RESIZED
          SDL_EVENT_WINDOW_MINIMIZED
          SDL_EVENT_WINDOW_MAXIMIZED
          SDL_EVENT_WINDOW_RESTORED
          SDL_EVENT_WINDOW_MOUSE_ENTER
          SDL_EVENT_WINDOW_MOUSE_LEAVE
          SDL_EVENT_WINDOW_FOCUS_GAINED
          SDL_EVENT_WINDOW_FOCUS_LOST
          SDL_EVENT_WINDOW_CLOSE_REQUESTED
          SDL_EVENT_WINDOW_HIT_TEST
          SDL_EVENT_WINDOW_ICCPROF_CHANGED
          SDL_EVENT_WINDOW_DISPLAY_CHANGED
          SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED
          SDL_EVENT_WINDOW_SAFE_AREA_CHANGED
          SDL_EVENT_WINDOW_OCCLUDED
          SDL_EVENT_WINDOW_ENTER_FULLSCREEN
          SDL_EVENT_WINDOW_LEAVE_FULLSCREEN
          SDL_EVENT_WINDOW_DESTROYED
          SDL_EVENT_WINDOW_HDR_STATE_CHANGED
          SDL_EVENT_WINDOW_FIRST
          SDL_EVENT_WINDOW_LAST
          SDL_EVENT_KEY_DOWN
          SDL_EVENT_KEY_UP
          SDL_EVENT_TEXT_EDITING
          SDL_EVENT_TEXT_INPUT
          SDL_EVENT_KEYMAP_CHANGED
          SDL_EVENT_KEYBOARD_ADDED
          SDL_EVENT_KEYBOARD_REMOVED
          SDL_EVENT_TEXT_EDITING_CANDIDATES
          SDL_EVENT_MOUSE_MOTION
          SDL_EVENT_MOUSE_BUTTON_DOWN
          SDL_EVENT_MOUSE_BUTTON_UP
          SDL_EVENT_MOUSE_WHEEL
          SDL_EVENT_MOUSE_ADDED
          SDL_EVENT_MOUSE_REMOVED
          SDL_EVENT_JOYSTICK_AXIS_MOTION
          SDL_EVENT_JOYSTICK_BALL_MOTION
          SDL_EVENT_JOYSTICK_HAT_MOTION
          SDL_EVENT_JOYSTICK_BUTTON_DOWN
          SDL_EVENT_JOYSTICK_BUTTON_UP
          SDL_EVENT_JOYSTICK_ADDED
          SDL_EVENT_JOYSTICK_REMOVED
          SDL_EVENT_JOYSTICK_BATTERY_UPDATED
          SDL_EVENT_JOYSTICK_UPDATE_COMPLETE
          SDL_EVENT_GAMEPAD_AXIS_MOTION
          SDL_EVENT_GAMEPAD_BUTTON_DOWN
          SDL_EVENT_GAMEPAD_BUTTON_UP
          SDL_EVENT_GAMEPAD_ADDED
          SDL_EVENT_GAMEPAD_REMOVED
          SDL_EVENT_GAMEPAD_REMAPPED
          SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN
          SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION
          SDL_EVENT_GAMEPAD_TOUCHPAD_UP
          SDL_EVENT_GAMEPAD_SENSOR_UPDATE
          SDL_EVENT_GAMEPAD_UPDATE_COMPLETE
          SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED
          SDL_EVENT_FINGER_DOWN
          SDL_EVENT_FINGER_UP
          SDL_EVENT_FINGER_MOTION
          SDL_EVENT_FINGER_CANCELED
          SDL_EVENT_CLIPBOARD_UPDATE
          SDL_EVENT_DROP_FILE
          SDL_EVENT_DROP_TEXT
          SDL_EVENT_DROP_BEGIN
          SDL_EVENT_DROP_COMPLETE
          SDL_EVENT_DROP_POSITION
          SDL_EVENT_AUDIO_DEVICE_ADDED
          SDL_EVENT_AUDIO_DEVICE_REMOVED
          SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED
          SDL_EVENT_SENSOR_UPDATE
          SDL_EVENT_PEN_PROXIMITY_IN
          SDL_EVENT_PEN_PROXIMITY_OUT
          SDL_EVENT_PEN_DOWN
          SDL_EVENT_PEN_UP
          SDL_EVENT_PEN_BUTTON_DOWN
          SDL_EVENT_PEN_BUTTON_UP
          SDL_EVENT_PEN_MOTION
          SDL_EVENT_PEN_AXIS
          SDL_EVENT_CAMERA_DEVICE_ADDED
          SDL_EVENT_CAMERA_DEVICE_REMOVED
          SDL_EVENT_CAMERA_DEVICE_APPROVED
          SDL_EVENT_CAMERA_DEVICE_DENIED
          SDL_EVENT_RENDER_TARGETS_RESET
          SDL_EVENT_RENDER_DEVICE_RESET
          SDL_EVENT_RENDER_DEVICE_LOST
          SDL_EVENT_PRIVATE0
          SDL_EVENT_PRIVATE1
          SDL_EVENT_PRIVATE2
          SDL_EVENT_PRIVATE3
          SDL_EVENT_POLL_SENTINEL
          SDL_EVENT_USER

          SDL_WindowFlags
          SDL_WINDOW_FULLSCREEN
          SDL_WINDOW_OPENGL
          SDL_WINDOW_OCCLUDED
          SDL_WINDOW_HIDDEN
          SDL_WINDOW_BORDERLESS
          SDL_WINDOW_RESIZABLE
          SDL_WINDOW_MINIMIZED
          SDL_WINDOW_MAXIMIZED
          SDL_WINDOW_MOUSE_GRABBED
          SDL_WINDOW_INPUT_FOCUS
          SDL_WINDOW_MOUSE_FOCUS
          SDL_WINDOW_EXTERNAL
          SDL_WINDOW_MODAL
          SDL_WINDOW_HIGH_PIXEL_DENSITY
          SDL_WINDOW_MOUSE_CAPTURE
          SDL_WINDOW_MOUSE_RELATIVE_MODE
          SDL_WINDOW_ALWAYS_ON_TOP
          SDL_WINDOW_UTILITY
          SDL_WINDOW_TOOLTIP
          SDL_WINDOW_POPUP_MENU
          SDL_WINDOW_KEYBOARD_GRABBED
          SDL_WINDOW_VULKAN
          SDL_WINDOW_METAL
          SDL_WINDOW_TRANSPARENT
          SDL_WINDOW_NOT_FOCUSABLE

          SDL_InitFlags
          SDL_INIT_AUDIO
          SDL_INIT_VIDEO
          SDL_INIT_JOYSTICK
          SDL_INIT_HAPTIC
          SDL_INIT_GAMEPAD
          SDL_INIT_EVENTS
          SDL_INIT_SENSOR
          SDL_INIT_CAMERA

          SDL_GPUTextureFormat
          SDL_GPU_TEXTUREFORMAT_INVALID
          SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM
          SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM
          SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB
          SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM_SRGB
          SDL_GPU_TEXTUREFORMAT_D16_UNORM
          SDL_GPU_TEXTUREFORMAT_D32_FLOAT
          SDL_GPU_TEXTUREFORMAT_D32_FLOAT_S8_UINT

          SDL_MouseWheelDirection
          SDL_MOUSEWHEEL_NORMAL
          SDL_MOUSEWHEEL_FLIPPED

          SDL_GPULoadOp
          SDL_GPU_LOADOP_LOAD
          SDL_GPU_LOADOP_CLEAR
          SDL_GPU_LOADOP_DONT_CARE

          SDL_GPUStoreOp
          SDL_GPU_STOREOP_STORE
          SDL_GPU_STOREOP_DONT_CARE
          SDL_GPU_STOREOP_RESOLVE
          SDL_GPU_STOREOP_RESOLVE_AND_STORE

          SDL_GPUShaderStage
          SDL_GPU_SHADERSTAGE_VERTEX
          SDL_GPU_SHADERSTAGE_FRAGMENT

          SDL_GPUStencilOp
          SDL_GPU_STENCILOP_INVALID
          SDL_GPU_STENCILOP_KEEP
          SDL_GPU_STENCILOP_ZERO
          SDL_GPU_STENCILOP_REPLACE
          SDL_GPU_STENCILOP_INCREMENT_AND_CLAMP
          SDL_GPU_STENCILOP_DECREMENT_AND_CLAMP
          SDL_GPU_STENCILOP_INVERT
          SDL_GPU_STENCILOP_INCREMENT_AND_WRAP
          SDL_GPU_STENCILOP_DECREMENT_AND_WRAP

          SDL_GPUCompareOp
          SDL_GPU_COMPAREOP_INVALID
          SDL_GPU_COMPAREOP_NEVER
          SDL_GPU_COMPAREOP_LESS
          SDL_GPU_COMPAREOP_EQUAL
          SDL_GPU_COMPAREOP_LESS_OR_EQUAL
          SDL_GPU_COMPAREOP_GREATER
          SDL_GPU_COMPAREOP_NOT_EQUAL
          SDL_GPU_COMPAREOP_GREATER_OR_EQUAL
          SDL_GPU_COMPAREOP_ALWAYS

          SDL_GPUBlendFactor
          SDL_GPU_BLENDFACTOR_INVALID
          SDL_GPU_BLENDFACTOR_ZERO
          SDL_GPU_BLENDFACTOR_ONE
          SDL_GPU_BLENDFACTOR_SRC_COLOR
          SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_COLOR
          SDL_GPU_BLENDFACTOR_DST_COLOR
          SDL_GPU_BLENDFACTOR_ONE_MINUS_DST_COLOR
          SDL_GPU_BLENDFACTOR_SRC_ALPHA
          SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
          SDL_GPU_BLENDFACTOR_DST_ALPHA
          SDL_GPU_BLENDFACTOR_ONE_MINUS_DST_ALPHA
          SDL_GPU_BLENDFACTOR_CONSTANT_COLOR
          SDL_GPU_BLENDFACTOR_ONE_MINUS_CONSTANT_COLOR
          SDL_GPU_BLENDFACTOR_SRC_ALPHA_SATURATE

          SDL_GPUBlendOp
          SDL_GPU_BLENDOP_INVALID
          SDL_GPU_BLENDOP_ADD
          SDL_GPU_BLENDOP_SUBTRACT
          SDL_GPU_BLENDOP_REVERSE_SUBTRACT
          SDL_GPU_BLENDOP_MIN
          SDL_GPU_BLENDOP_MAX

          SDL_GPUCullMode
          SDL_GPU_CULLMODE_NONE
          SDL_GPU_CULLMODE_FRONT
          SDL_GPU_CULLMODE_BACK

          SDL_GPUFillMode
          SDL_GPU_FILLMODE_FILL
          SDL_GPU_FILLMODE_LINE

          SDL_GPUFrontFace
          SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
          SDL_GPU_FRONTFACE_CLOCKWISE

          SDL_GPUSampleCount
          SDL_GPU_SAMPLECOUNT_1
          SDL_GPU_SAMPLECOUNT_2
          SDL_GPU_SAMPLECOUNT_4
          SDL_GPU_SAMPLECOUNT_8

          SDL_GPUVertexElementFormat
          SDL_GPU_VERTEXELEMENTFORMAT_INVALID
          SDL_GPU_VERTEXELEMENTFORMAT_INT
          SDL_GPU_VERTEXELEMENTFORMAT_INT2
          SDL_GPU_VERTEXELEMENTFORMAT_INT3
          SDL_GPU_VERTEXELEMENTFORMAT_INT4
          SDL_GPU_VERTEXELEMENTFORMAT_UINT
          SDL_GPU_VERTEXELEMENTFORMAT_UINT2
          SDL_GPU_VERTEXELEMENTFORMAT_UINT3
          SDL_GPU_VERTEXELEMENTFORMAT_UINT4
          SDL_GPU_VERTEXELEMENTFORMAT_FLOAT
          SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2
          SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
          SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4
          SDL_GPU_VERTEXELEMENTFORMAT_BYTE2
          SDL_GPU_VERTEXELEMENTFORMAT_BYTE4
          SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2
          SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4
          SDL_GPU_VERTEXELEMENTFORMAT_BYTE2_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_BYTE4_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_SHORT2
          SDL_GPU_VERTEXELEMENTFORMAT_SHORT4
          SDL_GPU_VERTEXELEMENTFORMAT_USHORT2
          SDL_GPU_VERTEXELEMENTFORMAT_USHORT4
          SDL_GPU_VERTEXELEMENTFORMAT_SHORT2_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_SHORT4_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_USHORT2_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_USHORT4_NORM
          SDL_GPU_VERTEXELEMENTFORMAT_HALF2
          SDL_GPU_VERTEXELEMENTFORMAT_HALF4

          SDL_GPUVertexInputRate
          SDL_GPU_VERTEXINPUTRATE_VERTEX
          SDL_GPU_VERTEXINPUTRATE_INSTANCE

          SDL_GPUPrimitiveType
          SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
          SDL_GPU_PRIMITIVETYPE_TRIANGLESTRIP
          SDL_GPU_PRIMITIVETYPE_LINELIST
          SDL_GPU_PRIMITIVETYPE_LINESTRIP
          SDL_GPU_PRIMITIVETYPE_POINTLIST

          SDL_GPUTransferBufferUsage
          SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
          SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD

          SDL_GPUIndexElementSize
          SDL_GPU_INDEXELEMENTSIZE_16BIT
          SDL_GPU_INDEXELEMENTSIZE_32BIT

          SDL_GPUTextureType
          SDL_GPU_TEXTURETYPE_2D
          SDL_GPU_TEXTURETYPE_2D_ARRAY
          SDL_GPU_TEXTURETYPE_3D
          SDL_GPU_TEXTURETYPE_CUBE
          SDL_GPU_TEXTURETYPE_CUBE_ARRAY

          SDL_GPUSamplerAddressMode
          SDL_GPU_SAMPLERADDRESSMODE_REPEAT
          SDL_GPU_SAMPLERADDRESSMODE_MIRRORED_REPEAT
          SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE

          SDL_GPUSamplerMipmapMode
          SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
          SDL_GPU_SAMPLERMIPMAPMODE_LINEAR

          SDL_GPUFilter
          SDL_GPU_FILTER_NEAREST
          SDL_GPU_FILTER_LINEAR)

  (import (chezscheme)
          (only (ffi)
            define-foreign-procedure
            define-ftype-enum
            bool))

  ; https://wiki.libsdl.org/SDL3/SDL_Window
  (define-ftype SDL_Window (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDevice
  (define-ftype SDL_GPUDevice (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUCommandBuffer
  (define-ftype SDL_GPUCommandBuffer (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUFence
  (define-ftype SDL_GPUFence (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTexture
  (define-ftype SDL_GPUTexture (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPURenderPass
  (define-ftype SDL_GPURenderPass (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUShader
  (define-ftype SDL_GPUShader (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipeline
  (define-ftype SDL_GPUGraphicsPipeline (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBuffer
  (define-ftype SDL_GPUBuffer (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTransferBuffer
  (define-ftype SDL_GPUTransferBuffer (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUCopyPass
  (define-ftype SDL_GPUCopyPass (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUSampler
  (define-ftype SDL_GPUSampler (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUShaderFormat
  (define-ftype-enum SDL_GPUShaderFormat unsigned-32
    [SDL_GPU_SHADERFORMAT_SPIRV                 #b000010])

  ; https://wiki.libsdl.org/SDL3/SDL_EventType
  (define-ftype-enum SDL_EventType unsigned-32
    [SDL_EVENT_QUIT                             #x100]
    [SDL_EVENT_TERMINATING]
    [SDL_EVENT_LOW_MEMORY]
    [SDL_EVENT_WILL_ENTER_BACKGROUND]
    [SDL_EVENT_DID_ENTER_BACKGROUND]
    [SDL_EVENT_WILL_ENTER_FOREGROUND]
    [SDL_EVENT_DID_ENTER_FOREGROUND]
    [SDL_EVENT_LOCALE_CHANGED]
    [SDL_EVENT_SYSTEM_THEME_CHANGED]
    [SDL_EVENT_DISPLAY_ORIENTATION              #x151]
    [SDL_EVENT_DISPLAY_ADDED]
    [SDL_EVENT_DISPLAY_REMOVED]
    [SDL_EVENT_DISPLAY_MOVED]
    [SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED]
    [SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED]
    [SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED]
    [SDL_EVENT_DISPLAY_FIRST                    #x151]
    [SDL_EVENT_DISPLAY_LAST                     #x157]
    [SDL_EVENT_WINDOW_SHOWN                     #x202]
    [SDL_EVENT_WINDOW_HIDDEN]
    [SDL_EVENT_WINDOW_EXPOSED]
    [SDL_EVENT_WINDOW_MOVED]
    [SDL_EVENT_WINDOW_RESIZED]
    [SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED]
    [SDL_EVENT_WINDOW_METAL_VIEW_RESIZED]
    [SDL_EVENT_WINDOW_MINIMIZED]
    [SDL_EVENT_WINDOW_MAXIMIZED]
    [SDL_EVENT_WINDOW_RESTORED]
    [SDL_EVENT_WINDOW_MOUSE_ENTER]
    [SDL_EVENT_WINDOW_MOUSE_LEAVE]
    [SDL_EVENT_WINDOW_FOCUS_GAINED]
    [SDL_EVENT_WINDOW_FOCUS_LOST]
    [SDL_EVENT_WINDOW_CLOSE_REQUESTED]
    [SDL_EVENT_WINDOW_HIT_TEST]
    [SDL_EVENT_WINDOW_ICCPROF_CHANGED]
    [SDL_EVENT_WINDOW_DISPLAY_CHANGED]
    [SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED]
    [SDL_EVENT_WINDOW_SAFE_AREA_CHANGED]
    [SDL_EVENT_WINDOW_OCCLUDED]
    [SDL_EVENT_WINDOW_ENTER_FULLSCREEN]
    [SDL_EVENT_WINDOW_LEAVE_FULLSCREEN]
    [SDL_EVENT_WINDOW_DESTROYED]
    [SDL_EVENT_WINDOW_HDR_STATE_CHANGED]
    [SDL_EVENT_WINDOW_FIRST                     #x202]
    [SDL_EVENT_WINDOW_LAST                      #x21A]
    [SDL_EVENT_KEY_DOWN                         #x300]
    [SDL_EVENT_KEY_UP]
    [SDL_EVENT_TEXT_EDITING]
    [SDL_EVENT_TEXT_INPUT]
    [SDL_EVENT_KEYMAP_CHANGED]
    [SDL_EVENT_KEYBOARD_ADDED]
    [SDL_EVENT_KEYBOARD_REMOVED]
    [SDL_EVENT_TEXT_EDITING_CANDIDATES]
    [SDL_EVENT_MOUSE_MOTION                     #x400]
    [SDL_EVENT_MOUSE_BUTTON_DOWN]
    [SDL_EVENT_MOUSE_BUTTON_UP]
    [SDL_EVENT_MOUSE_WHEEL]
    [SDL_EVENT_MOUSE_ADDED]
    [SDL_EVENT_MOUSE_REMOVED]
    [SDL_EVENT_JOYSTICK_AXIS_MOTION             #x600]
    [SDL_EVENT_JOYSTICK_BALL_MOTION]
    [SDL_EVENT_JOYSTICK_HAT_MOTION]
    [SDL_EVENT_JOYSTICK_BUTTON_DOWN]
    [SDL_EVENT_JOYSTICK_BUTTON_UP]
    [SDL_EVENT_JOYSTICK_ADDED]
    [SDL_EVENT_JOYSTICK_REMOVED]
    [SDL_EVENT_JOYSTICK_BATTERY_UPDATED]
    [SDL_EVENT_JOYSTICK_UPDATE_COMPLETE]
    [SDL_EVENT_GAMEPAD_AXIS_MOTION              #x650]
    [SDL_EVENT_GAMEPAD_BUTTON_DOWN]
    [SDL_EVENT_GAMEPAD_BUTTON_UP]
    [SDL_EVENT_GAMEPAD_ADDED]
    [SDL_EVENT_GAMEPAD_REMOVED]
    [SDL_EVENT_GAMEPAD_REMAPPED]
    [SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN]
    [SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION]
    [SDL_EVENT_GAMEPAD_TOUCHPAD_UP]
    [SDL_EVENT_GAMEPAD_SENSOR_UPDATE]
    [SDL_EVENT_GAMEPAD_UPDATE_COMPLETE]
    [SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED]
    [SDL_EVENT_FINGER_DOWN                      #x700]
    [SDL_EVENT_FINGER_UP]
    [SDL_EVENT_FINGER_MOTION]
    [SDL_EVENT_FINGER_CANCELED]
    [SDL_EVENT_CLIPBOARD_UPDATE                 #x900]
    [SDL_EVENT_DROP_FILE                        #x1000]
    [SDL_EVENT_DROP_TEXT]
    [SDL_EVENT_DROP_BEGIN]
    [SDL_EVENT_DROP_COMPLETE]
    [SDL_EVENT_DROP_POSITION]
    [SDL_EVENT_AUDIO_DEVICE_ADDED               #x1100]
    [SDL_EVENT_AUDIO_DEVICE_REMOVED]
    [SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED]
    [SDL_EVENT_SENSOR_UPDATE                    #x1200]
    [SDL_EVENT_PEN_PROXIMITY_IN                 #x1300]
    [SDL_EVENT_PEN_PROXIMITY_OUT]
    [SDL_EVENT_PEN_DOWN]
    [SDL_EVENT_PEN_UP]
    [SDL_EVENT_PEN_BUTTON_DOWN]
    [SDL_EVENT_PEN_BUTTON_UP]
    [SDL_EVENT_PEN_MOTION]
    [SDL_EVENT_PEN_AXIS]
    [SDL_EVENT_CAMERA_DEVICE_ADDED              #x1400]
    [SDL_EVENT_CAMERA_DEVICE_REMOVED]
    [SDL_EVENT_CAMERA_DEVICE_APPROVED]
    [SDL_EVENT_CAMERA_DEVICE_DENIED]
    [SDL_EVENT_RENDER_TARGETS_RESET             #x2000]
    [SDL_EVENT_RENDER_DEVICE_RESET]
    [SDL_EVENT_RENDER_DEVICE_LOST]
    [SDL_EVENT_PRIVATE0                         #x4000]
    [SDL_EVENT_PRIVATE1]
    [SDL_EVENT_PRIVATE2]
    [SDL_EVENT_PRIVATE3]
    [SDL_EVENT_POLL_SENTINEL                    #x7F00]
    [SDL_EVENT_USER                             #x8000])

  ; https://wiki.libsdl.org/SDL3/SDL_WindowFlags
  (define-ftype-enum SDL_WindowFlags unsigned-64
    [SDL_WINDOW_FULLSCREEN                      #x0000000000000001]
    [SDL_WINDOW_OPENGL                          #x0000000000000002]
    [SDL_WINDOW_OCCLUDED                        #x0000000000000004]
    [SDL_WINDOW_HIDDEN                          #x0000000000000008]
    [SDL_WINDOW_BORDERLESS                      #x0000000000000010]
    [SDL_WINDOW_RESIZABLE                       #x0000000000000020]
    [SDL_WINDOW_MINIMIZED                       #x0000000000000040]
    [SDL_WINDOW_MAXIMIZED                       #x0000000000000080]
    [SDL_WINDOW_MOUSE_GRABBED                   #x0000000000000100]
    [SDL_WINDOW_INPUT_FOCUS                     #x0000000000000200]
    [SDL_WINDOW_MOUSE_FOCUS                     #x0000000000000400]
    [SDL_WINDOW_EXTERNAL                        #x0000000000000800]
    [SDL_WINDOW_MODAL                           #x0000000000001000]
    [SDL_WINDOW_HIGH_PIXEL_DENSITY              #x0000000000002000]
    [SDL_WINDOW_MOUSE_CAPTURE                   #x0000000000004000]
    [SDL_WINDOW_MOUSE_RELATIVE_MODE             #x0000000000008000]
    [SDL_WINDOW_ALWAYS_ON_TOP                   #x0000000000010000]
    [SDL_WINDOW_UTILITY                         #x0000000000020000]
    [SDL_WINDOW_TOOLTIP                         #x0000000000040000]
    [SDL_WINDOW_POPUP_MENU                      #x0000000000080000]
    [SDL_WINDOW_KEYBOARD_GRABBED                #x0000000000100000]
    [SDL_WINDOW_VULKAN                          #x0000000010000000]
    [SDL_WINDOW_METAL                           #x0000000020000000]
    [SDL_WINDOW_TRANSPARENT                     #x0000000040000000]
    [SDL_WINDOW_NOT_FOCUSABLE                   #x0000000080000000])

  ; https://wiki.libsdl.org/SDL3/SDL_InitFlags
  (define-ftype-enum SDL_InitFlags unsigned-32
    [SDL_INIT_AUDIO                             #x00000010]
    [SDL_INIT_VIDEO                             #x00000020]
    [SDL_INIT_JOYSTICK                          #x00000200]
    [SDL_INIT_HAPTIC                            #x00001000]
    [SDL_INIT_GAMEPAD                           #x00002000]
    [SDL_INIT_EVENTS                            #x00004000]
    [SDL_INIT_SENSOR                            #x00008000]
    [SDL_INIT_CAMERA                            #x00010000])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureFormat
  (define-ftype-enum SDL_GPUTextureFormat unsigned-32
    [SDL_GPU_TEXTUREFORMAT_INVALID              0]
    [SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM       4]
    [SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM       12]
    [SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB  52]
    [SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM_SRGB  53]
    [SDL_GPU_TEXTUREFORMAT_D16_UNORM            58]
    [SDL_GPU_TEXTUREFORMAT_D32_FLOAT            60]
    [SDL_GPU_TEXTUREFORMAT_D32_FLOAT_S8_UINT    62])

  ; https://wiki.libsdl.org/SDL3/SDL_MouseWheelDirection
  (define-ftype-enum SDL_MouseWheelDirection unsigned-32
    [SDL_MOUSEWHEEL_NORMAL]
    [SDL_MOUSEWHEEL_FLIPPED])

  ; https://wiki.libsdl.org/SDL3/SDL_WindowID
  (define-ftype SDL_WindowID            unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardID
  (define-ftype SDL_KeyboardID          unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_MouseID
  (define-ftype SDL_MouseID             unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonFlags
  (define-ftype SDL_MouseButtonFlags
    (bits [left-button                  unsigned 1]
          [middle-button                unsigned 1]
          [right-button                 unsigned 1]
          [x1-button                    unsigned 1]
          [x2-button                    unsigned 1]
          [_                            unsigned 27]))

  ; https://wiki.libsdl.org/SDL3/SDL_Scancode
  (define-ftype SDL_Scancode unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_Keycode
  (define-ftype SDL_Keycode unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_Keymod
  (define-ftype SDL_Keymod
    (bits [left-shift                   unsigned 1]
          [right-shift                  unsigned 1]
          [_                            unsigned 4]
          [left-ctrl                    unsigned 1]
          [right-ctrl                   unsigned 1]
          [left-alt                     unsigned 1]
          [right-alt                    unsigned 1]
          [_                            unsigned 6]))

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardEvent
  (define-ftype SDL_KeyboardEvent
    (struct [_                          SDL_EventType]
            [_                          unsigned-32]
            [timestamp                  unsigned-64]
            [windowID                   SDL_WindowID]
            [which                      SDL_KeyboardID]
            [scancode                   SDL_Scancode]
            [key                        SDL_Keycode]
            [mod                        SDL_Keymod]
            [raw                        unsigned-16]
            [down                       unsigned-8]
            [repeat                     unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseMotionEvent
  (define-ftype SDL_MouseMotionEvent
    (struct [_                          SDL_EventType]
            [_                          unsigned-32]
            [timestamp                  unsigned-64]
            [windowID                   SDL_WindowID]
            [which                      SDL_MouseID]
            [state                      SDL_MouseButtonFlags]
            [x                          float]
            [y                          float]
            [xrel                       float]
            [yrel                       float]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonEvent
  (define-ftype SDL_MouseButtonEvent
    (struct [_                          SDL_EventType]
            [_                          unsigned-32]
            [timestamp                  unsigned-64]
            [windowID                   SDL_WindowID]
            [which                      SDL_MouseID]
            [button                     unsigned-8]
            [down                       unsigned-8]
            [clicks                     unsigned-8]
            [_                          unsigned-8]
            [x                          float]
            [y                          float]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseWheelEvent
  (define-ftype SDL_MouseWheelEvent
    (struct [_                          SDL_EventType]
            [_                          unsigned-32]
            [timestamp                  unsigned-64]
            [windowID                   SDL_WindowID]
            [which                      SDL_MouseID]
            [x                          float]
            [y                          float]
            [direction                  unsigned-32]
            [mouse_x                    float]
            [mouse_y                    float]))

  ; https://wiki.libsdl.org/SDL3/SDL_Event
  (define-ftype SDL_Event
    (union
      [type                             SDL_EventType]
      [key                              SDL_KeyboardEvent]
      [motion                           SDL_MouseMotionEvent]
      [button                           SDL_MouseButtonEvent]
      [wheel                            SDL_MouseWheelEvent]
      [_                                (array 128 unsigned-8)]))

  ; https://wiki.libsdl.org/SDL3/SDL_FColor
  (define-ftype SDL_FColor
    (struct [r float]
            [g float]
            [b float]
            [a float]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPULoadOp
  (define-ftype-enum SDL_GPULoadOp unsigned-32
    [SDL_GPU_LOADOP_LOAD]
    [SDL_GPU_LOADOP_CLEAR]
    [SDL_GPU_LOADOP_DONT_CARE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUStoreOp
  (define-ftype-enum SDL_GPUStoreOp unsigned-32
    [SDL_GPU_STOREOP_STORE]
    [SDL_GPU_STOREOP_DONT_CARE]
    [SDL_GPU_STOREOP_RESOLVE]
    [SDL_GPU_STOREOP_RESOLVE_AND_STORE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetInfo
  (define-ftype SDL_GPUColorTargetInfo
    (struct [texture                    (* SDL_GPUTexture)]
            [mip_level                  unsigned-32]
            [layer_or_depth_plane       unsigned-32]
            [clear_color                SDL_FColor]
            [load_op                    SDL_GPULoadOp]
            [store_op                   SDL_GPUStoreOp]
            [resolve_texture            (* SDL_GPUTexture)]
            [resolve_mip_level          unsigned-32]
            [resolve_layer              unsigned-32]
            [cycle                      bool]
            [cycle_resolve_texture      bool]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDepthStencilTargetInfo
  (define-ftype SDL_GPUDepthStencilTargetInfo
    (struct [texture                    (* SDL_GPUTexture)]
            [clear_depth                float]
            [load_op                    SDL_GPULoadOp]
            [store_op                   SDL_GPUStoreOp]
            [stencil_load_op            SDL_GPULoadOp]
            [stencil_store_op           SDL_GPUStoreOp]
            [cycle                      bool]
            [clear_stencil              unsigned-8]
            [mip_level                  unsigned-8]
            [layer                      unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_PropertiesID
  (define-ftype SDL_PropertiesID unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_GPUShaderStage
  (define-ftype-enum SDL_GPUShaderStage unsigned-32
    [SDL_GPU_SHADERSTAGE_VERTEX]
    [SDL_GPU_SHADERSTAGE_FRAGMENT])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUShaderCreateInfo
  (define-ftype SDL_GPUShaderCreateInfo
    (struct [code_size                  size_t]
            [code                       (* unsigned-8)]
            [entrypoint                 (* char)]
            [format                     SDL_GPUShaderFormat]
            [stage                      SDL_GPUShaderStage]
            [num_samplers               unsigned-32]
            [num_storage_textures       unsigned-32]
            [num_storage_buffers        unsigned-32]
            [num_uniform_buffers        unsigned-32]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUStencilOp
  (define-ftype-enum SDL_GPUStencilOp unsigned-32
    [SDL_GPU_STENCILOP_INVALID]
    [SDL_GPU_STENCILOP_KEEP]
    [SDL_GPU_STENCILOP_ZERO]
    [SDL_GPU_STENCILOP_REPLACE]
    [SDL_GPU_STENCILOP_INCREMENT_AND_CLAMP]
    [SDL_GPU_STENCILOP_DECREMENT_AND_CLAMP]
    [SDL_GPU_STENCILOP_INVERT]
    [SDL_GPU_STENCILOP_INCREMENT_AND_WRAP]
    [SDL_GPU_STENCILOP_DECREMENT_AND_WRAP])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUCompareOp
  (define-ftype-enum SDL_GPUCompareOp unsigned-32
    [SDL_GPU_COMPAREOP_INVALID]
    [SDL_GPU_COMPAREOP_NEVER]
    [SDL_GPU_COMPAREOP_LESS]
    [SDL_GPU_COMPAREOP_EQUAL]
    [SDL_GPU_COMPAREOP_LESS_OR_EQUAL]
    [SDL_GPU_COMPAREOP_GREATER]
    [SDL_GPU_COMPAREOP_NOT_EQUAL]
    [SDL_GPU_COMPAREOP_GREATER_OR_EQUAL]
    [SDL_GPU_COMPAREOP_ALWAYS])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUStencilOpState
  (define-ftype SDL_GPUStencilOpState
    (struct [fail_op                    SDL_GPUStencilOp]
            [pass_op                    SDL_GPUStencilOp]
            [depth_fail_op              SDL_GPUStencilOp]
            [compare_op                 SDL_GPUCompareOp]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDepthStencilState
  (define-ftype SDL_GPUDepthStencilState
    (struct [compare_op                 SDL_GPUCompareOp]
            [back_stencil_state         SDL_GPUStencilOpState]
            [front_stencil_state        SDL_GPUStencilOpState]
            [compare_mask               unsigned-8]
            [write_mask                 unsigned-8]
            [enable_depth_test          bool]
            [enable_depth_write         bool]
            [enable_stencil_test        bool]
            [_                          unsigned-8]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUColorComponentFlags
  (define-ftype SDL_GPUColorComponentFlags
    (bits [r                            unsigned 1]
          [g                            unsigned 1]
          [b                            unsigned 1]
          [a                            unsigned 1]
          [_                            unsigned 4]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBlendFactor
  (define-ftype-enum SDL_GPUBlendFactor unsigned-32
    [SDL_GPU_BLENDFACTOR_INVALID]
    [SDL_GPU_BLENDFACTOR_ZERO]
    [SDL_GPU_BLENDFACTOR_ONE]
    [SDL_GPU_BLENDFACTOR_SRC_COLOR]
    [SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_COLOR]
    [SDL_GPU_BLENDFACTOR_DST_COLOR]
    [SDL_GPU_BLENDFACTOR_ONE_MINUS_DST_COLOR]
    [SDL_GPU_BLENDFACTOR_SRC_ALPHA]
    [SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA]
    [SDL_GPU_BLENDFACTOR_DST_ALPHA]
    [SDL_GPU_BLENDFACTOR_ONE_MINUS_DST_ALPHA]
    [SDL_GPU_BLENDFACTOR_CONSTANT_COLOR]
    [SDL_GPU_BLENDFACTOR_ONE_MINUS_CONSTANT_COLOR]
    [SDL_GPU_BLENDFACTOR_SRC_ALPHA_SATURATE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBlendOp
  (define-ftype-enum SDL_GPUBlendOp unsigned-32
    [SDL_GPU_BLENDOP_INVALID]
    [SDL_GPU_BLENDOP_ADD]
    [SDL_GPU_BLENDOP_SUBTRACT]
    [SDL_GPU_BLENDOP_REVERSE_SUBTRACT]
    [SDL_GPU_BLENDOP_MIN]
    [SDL_GPU_BLENDOP_MAX])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetBlendState
  (define-ftype SDL_GPUColorTargetBlendState
    (struct [src_color_blendfactor      SDL_GPUBlendFactor]
            [dst_color_blendfactor      SDL_GPUBlendFactor]
            [color_blend_op             SDL_GPUBlendOp]
            [src_alpha_blendfactor      SDL_GPUBlendFactor]
            [dst_alpha_blendfactor      SDL_GPUBlendFactor]
            [alpha_blend_op             SDL_GPUBlendOp]
            [color_write_mask           SDL_GPUColorComponentFlags]
            [enable_blend               bool]
            [enable_color_write_mask    bool]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetDescription
  (define-ftype SDL_GPUColorTargetDescription
    (struct [format                     SDL_GPUTextureFormat]
            [blend_state                SDL_GPUColorTargetBlendState]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipelineTargetInfo
  (define-ftype SDL_GPUGraphicsPipelineTargetInfo
    (struct [color_target_descriptions  (* SDL_GPUColorTargetDescription)]
            [num_color_targets          unsigned-32]
            [depth_stencil_format       SDL_GPUTextureFormat]
            [has_depth_stencil_target   bool]
            [_                          unsigned-8]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUCullMode
  (define-ftype-enum SDL_GPUCullMode unsigned-32
    [SDL_GPU_CULLMODE_NONE]
    [SDL_GPU_CULLMODE_FRONT]
    [SDL_GPU_CULLMODE_BACK])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUFillMode
  (define-ftype-enum SDL_GPUFillMode unsigned-32
    [SDL_GPU_FILLMODE_FILL]
    [SDL_GPU_FILLMODE_LINE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUFrontFace
  (define-ftype-enum SDL_GPUFrontFace unsigned-32
    [SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE]
    [SDL_GPU_FRONTFACE_CLOCKWISE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPURasterizerState
  (define-ftype SDL_GPURasterizerState
    (struct [fill_mode                  SDL_GPUFillMode]
            [cull_mode                  SDL_GPUCullMode]
            [front_face                 SDL_GPUFrontFace]
            [depth_bias_constant_factor float]
            [depth_bias_clamp           float]
            [depth_bias_slope_factor    float]
            [enable_depth_bias          bool]
            [enable_depth_clip          bool]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUSampleCount
  (define-ftype-enum SDL_GPUSampleCount unsigned-32
    [SDL_GPU_SAMPLECOUNT_1]
    [SDL_GPU_SAMPLECOUNT_2]
    [SDL_GPU_SAMPLECOUNT_4]
    [SDL_GPU_SAMPLECOUNT_8])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUMultisampleState
  (define-ftype SDL_GPUMultisampleState
    (struct [sample_count               SDL_GPUSampleCount]
            [sample_mask                unsigned-32]
            [enable_mask                bool]
            [enable_alpha_to_coverage   bool]
            [_                          unsigned-8]
            [_                          unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUVertexElementFormat
  (define-ftype-enum SDL_GPUVertexElementFormat unsigned-32
    [SDL_GPU_VERTEXELEMENTFORMAT_INVALID]
    [SDL_GPU_VERTEXELEMENTFORMAT_INT]
    [SDL_GPU_VERTEXELEMENTFORMAT_INT2]
    [SDL_GPU_VERTEXELEMENTFORMAT_INT3]
    [SDL_GPU_VERTEXELEMENTFORMAT_INT4]
    [SDL_GPU_VERTEXELEMENTFORMAT_UINT]
    [SDL_GPU_VERTEXELEMENTFORMAT_UINT2]
    [SDL_GPU_VERTEXELEMENTFORMAT_UINT3]
    [SDL_GPU_VERTEXELEMENTFORMAT_UINT4]
    [SDL_GPU_VERTEXELEMENTFORMAT_FLOAT]
    [SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2]
    [SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3]
    [SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4]
    [SDL_GPU_VERTEXELEMENTFORMAT_BYTE2]
    [SDL_GPU_VERTEXELEMENTFORMAT_BYTE4]
    [SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2]
    [SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4]
    [SDL_GPU_VERTEXELEMENTFORMAT_BYTE2_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_BYTE4_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_SHORT2]
    [SDL_GPU_VERTEXELEMENTFORMAT_SHORT4]
    [SDL_GPU_VERTEXELEMENTFORMAT_USHORT2]
    [SDL_GPU_VERTEXELEMENTFORMAT_USHORT4]
    [SDL_GPU_VERTEXELEMENTFORMAT_SHORT2_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_SHORT4_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_USHORT2_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_USHORT4_NORM]
    [SDL_GPU_VERTEXELEMENTFORMAT_HALF2]
    [SDL_GPU_VERTEXELEMENTFORMAT_HALF4])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUVertexAttribute
  (define-ftype SDL_GPUVertexAttribute
    (struct [location                   unsigned-32]
            [buffer_slot                unsigned-32]
            [format                     SDL_GPUVertexElementFormat]
            [offset                     unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUVertexInputRate
  (define-ftype-enum SDL_GPUVertexInputRate unsigned-32
    [SDL_GPU_VERTEXINPUTRATE_VERTEX]
    [SDL_GPU_VERTEXINPUTRATE_INSTANCE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUVertexBufferDescription
  (define-ftype SDL_GPUVertexBufferDescription
    (struct [slot                       unsigned-32]
            [pitch                      unsigned-32]
            [input_rate                 SDL_GPUVertexInputRate]
            [instance_step_rate         unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUVertexInputState
  (define-ftype SDL_GPUVertexInputState
    (struct [vertex_buffer_descriptions (* SDL_GPUVertexBufferDescription)]
            [num_vertex_buffers         unsigned-32]
            [vertex_attributes          (* SDL_GPUVertexAttribute)]
            [num_vertex_attributes      unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUPrimitiveType
  (define-ftype-enum SDL_GPUPrimitiveType unsigned-32
    [SDL_GPU_PRIMITIVETYPE_TRIANGLELIST]
    [SDL_GPU_PRIMITIVETYPE_TRIANGLESTRIP]
    [SDL_GPU_PRIMITIVETYPE_LINELIST]
    [SDL_GPU_PRIMITIVETYPE_LINESTRIP]
    [SDL_GPU_PRIMITIVETYPE_POINTLIST])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipelineCreateInfo
  (define-ftype SDL_GPUGraphicsPipelineCreateInfo
    (struct [vertex_shader              (* SDL_GPUShader)]
            [fragment_shader            (* SDL_GPUShader)]
            [vertex_input_state         SDL_GPUVertexInputState]
            [primitive_type             SDL_GPUPrimitiveType]
            [rasterizer_state           SDL_GPURasterizerState]
            [multisample_state          SDL_GPUMultisampleState]
            [depth_stencil_state        SDL_GPUDepthStencilState]
            [target_info                SDL_GPUGraphicsPipelineTargetInfo]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBufferUsageFlags
  (define-ftype SDL_GPUBufferUsageFlags
    (bits [vertex                       unsigned 1]
          [index                        unsigned 1]
          [indirect                     unsigned 1]
          [graphics-storage-read        unsigned 1]
          [compute-storage-read         unsigned 1]
          [compute-storage-write        unsigned 1]
          [_                            unsigned 26]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBufferCreateInfo
  (define-ftype SDL_GPUBufferCreateInfo
    (struct [usage                      SDL_GPUBufferUsageFlags]
            [size                       unsigned-32]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferUsage
  (define-ftype-enum SDL_GPUTransferBufferUsage unsigned-32
    [SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD]
    [SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferCreateInfo
  (define-ftype SDL_GPUTransferBufferCreateInfo
    (struct [usage                      SDL_GPUTransferBufferUsage]
            [size                       unsigned-32]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBufferRegion
  (define-ftype SDL_GPUBufferRegion
    (struct [buffer                     (* SDL_GPUBuffer)]
            [offset                     unsigned-32]
            [size                       unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferLocation
  (define-ftype SDL_GPUTransferBufferLocation
    (struct [transfer_buffer            (* SDL_GPUTransferBuffer)]
            [offset                     unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUBufferBinding
  (define-ftype SDL_GPUBufferBinding
    (struct [buffer                     (* SDL_GPUBuffer)]
            [offset                     unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUIndexElementSize
  (define-ftype-enum SDL_GPUIndexElementSize unsigned-32
    [SDL_GPU_INDEXELEMENTSIZE_16BIT]
    [SDL_GPU_INDEXELEMENTSIZE_32BIT])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureUsageFlags
  (define-ftype SDL_GPUTextureUsageFlags
    (bits [sampler                      unsigned 1]
          [color-target                 unsigned 1]
          [depth-stencil-target         unsigned 1]
          [graphics-storage-read        unsigned 1]
          [compute-storage-read         unsigned 1]
          [compute-storage-write        unsigned 1]
          [compute-storage-read/write   unsigned 1]
          [_                            unsigned 25]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureType
  (define-ftype-enum SDL_GPUTextureType unsigned-32
    [SDL_GPU_TEXTURETYPE_2D]
    [SDL_GPU_TEXTURETYPE_2D_ARRAY]
    [SDL_GPU_TEXTURETYPE_3D]
    [SDL_GPU_TEXTURETYPE_CUBE]
    [SDL_GPU_TEXTURETYPE_CUBE_ARRAY])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureCreateInfo
  (define-ftype SDL_GPUTextureCreateInfo
    (struct [type                       SDL_GPUTextureType]
            [format                     SDL_GPUTextureFormat]
            [usage                      SDL_GPUTextureUsageFlags]
            [width                      unsigned-32]
            [height                     unsigned-32]
            [layer_count_or_depth       unsigned-32]
            [num_levels                 unsigned-32]
            [sample_count               SDL_GPUSampleCount]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureRegion
  (define-ftype SDL_GPUTextureRegion
    (struct [texture                    (* SDL_GPUTexture)]
            [mip_level                  unsigned-32]
            [layer                      unsigned-32]
            [x                          unsigned-32]
            [y                          unsigned-32]
            [z                          unsigned-32]
            [w                          unsigned-32]
            [h                          unsigned-32]
            [d                          unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureTransferInfo
  (define-ftype SDL_GPUTextureTransferInfo
    (struct [transfer_buffer            (* SDL_GPUTransferBuffer)]
            [offset                     unsigned-32]
            [pixels_per_row             unsigned-32]
            [rows_per_layer             unsigned-32]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUSamplerAddressMode
  (define-ftype-enum SDL_GPUSamplerAddressMode unsigned-32
    [SDL_GPU_SAMPLERADDRESSMODE_REPEAT]
    [SDL_GPU_SAMPLERADDRESSMODE_MIRRORED_REPEAT]
    [SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUSamplerMipmapMode
  (define-ftype-enum SDL_GPUSamplerMipmapMode unsigned-32
    [SDL_GPU_SAMPLERMIPMAPMODE_NEAREST]
    [SDL_GPU_SAMPLERMIPMAPMODE_LINEAR])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUFilter
  (define-ftype-enum SDL_GPUFilter unsigned-32
    [SDL_GPU_FILTER_NEAREST]
    [SDL_GPU_FILTER_LINEAR])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUSamplerCreateInfo
  (define-ftype SDL_GPUSamplerCreateInfo
    (struct [min_filter                 SDL_GPUFilter]
            [mag_filter                 SDL_GPUFilter]
            [mipmap_mode                SDL_GPUSamplerMipmapMode]
            [address_mode_u             SDL_GPUSamplerAddressMode]
            [address_mode_v             SDL_GPUSamplerAddressMode]
            [address_mode_w             SDL_GPUSamplerAddressMode]
            [mip_lod_bias               float]
            [max_anisotropy             float]
            [compare_op                 SDL_GPUCompareOp]
            [min_lod                    float]
            [max_lod                    float]
            [enable_anisotropy          bool]
            [enable_compare             bool]
            [_                          unsigned-8]
            [_                          unsigned-8]
            [props                      SDL_PropertiesID]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTextureSamplerBinding
  (define-ftype SDL_GPUTextureSamplerBinding
    (struct [texture                    (* SDL_GPUTexture)]
            [sampler                    (* SDL_GPUSampler)]))

  ; https://wiki.libsdl.org/SDL3/SDL_Init
  (define-foreign-procedure SDL_Init (SDL_InitFlags) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_Quit
  (define-foreign-procedure SDL_Quit () void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateWindow
  (define-foreign-procedure SDL_CreateWindow (string int int SDL_WindowFlags) (* SDL_Window))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyWindow
  (define-foreign-procedure SDL_DestroyWindow ((* SDL_Window)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_PollEvent
  (define-foreign-procedure SDL_PollEvent ((* SDL_Event)) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_SetWindowRelativeMouseMode
  (define-foreign-procedure SDL_SetWindowRelativeMouseMode ((* SDL_Window) bool) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_WarpMouseInWindow
  (define-foreign-procedure SDL_WarpMouseInWindow ((* SDL_Window) float float) void)

  ; https://wiki.libsdl.org/SDL3/SDL_GetError
  (define-foreign-procedure SDL_GetError () (* char))

  ; https://wiki.libsdl.org/SDL3/SDL_GetTicks
  (define-foreign-procedure SDL_GetTicks () unsigned-64)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUDevice
  (define-foreign-procedure SDL_CreateGPUDevice (SDL_GPUShaderFormat bool string) (* SDL_GPUDevice))

  ; https://wiki.libsdl.org/SDL3/SDL_DestroyGPUDevice
  (define-foreign-procedure SDL_DestroyGPUDevice ((* SDL_GPUDevice)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_WaitForGPUIdle
  (define-foreign-procedure SDL_WaitForGPUIdle ((* SDL_GPUDevice)) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_ClaimWindowForGPUDevice
  (define-foreign-procedure SDL_ClaimWindowForGPUDevice ((* SDL_GPUDevice) (* SDL_Window)) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseWindowFromGPUDevice
  (define-foreign-procedure SDL_ReleaseWindowFromGPUDevice ((* SDL_GPUDevice) (* SDL_Window)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_GetWindowSizeInPixels
  (define-foreign-procedure SDL_GetWindowSizeInPixels ((* SDL_Window) (* int) (* int)) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_AcquireGPUCommandBuffer
  (define-foreign-procedure SDL_AcquireGPUCommandBuffer ((* SDL_GPUDevice)) (* SDL_GPUCommandBuffer))

  ; https://wiki.libsdl.org/SDL3/SDL_SubmitGPUCommandBuffer
  (define-foreign-procedure SDL_SubmitGPUCommandBuffer ((* SDL_GPUCommandBuffer)) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_SubmitGPUCommandBufferAndAcquireFence
  (define-foreign-procedure SDL_SubmitGPUCommandBufferAndAcquireFence ((* SDL_GPUCommandBuffer)) (* SDL_GPUFence))

  (define-ftype SDL_GPUFence* (* SDL_GPUFence))

  ; https://wiki.libsdl.org/SDL3/SDL_WaitForGPUFences
  (define-foreign-procedure SDL_WaitForGPUFences ((* SDL_GPUDevice) bool (* SDL_GPUFence*) unsigned-32) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUFence
  (define-foreign-procedure SDL_ReleaseGPUFence ((* SDL_GPUDevice) (* SDL_GPUFence)) void)

  (define-ftype SDL_GPUTexture* (* SDL_GPUTexture))

  ; https://wiki.libsdl.org/SDL3/SDL_WaitAndAcquireGPUSwapchainTexture
  (define-foreign-procedure SDL_WaitAndAcquireGPUSwapchainTexture ((* SDL_GPUCommandBuffer) (* SDL_Window) (* SDL_GPUTexture*) uptr uptr) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_BeginGPURenderPass
  (define-foreign-procedure SDL_BeginGPURenderPass ((* SDL_GPUCommandBuffer) (* SDL_GPUColorTargetInfo) unsigned-32 (* SDL_GPUDepthStencilTargetInfo)) (* SDL_GPURenderPass))

  ; https://wiki.libsdl.org/SDL3/SDL_EndGPURenderPass
  (define-foreign-procedure SDL_EndGPURenderPass ((* SDL_GPURenderPass)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_GetGPUSwapchainTextureFormat
  (define-foreign-procedure SDL_GetGPUSwapchainTextureFormat ((* SDL_GPUDevice) (* SDL_Window)) SDL_GPUTextureFormat)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUShader
  (define-foreign-procedure SDL_CreateGPUShader ((* SDL_GPUDevice) (* SDL_GPUShaderCreateInfo)) (* SDL_GPUShader))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUShader
  (define-foreign-procedure SDL_ReleaseGPUShader ((* SDL_GPUDevice) (* SDL_GPUShader)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUGraphicsPipeline
  (define-foreign-procedure SDL_CreateGPUGraphicsPipeline ((* SDL_GPUDevice) (* SDL_GPUGraphicsPipelineCreateInfo)) (* SDL_GPUGraphicsPipeline))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUGraphicsPipeline
  (define-foreign-procedure SDL_ReleaseGPUGraphicsPipeline ((* SDL_GPUDevice) (* SDL_GPUGraphicsPipeline)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_BindGPUGraphicsPipeline
  (define-foreign-procedure SDL_BindGPUGraphicsPipeline ((* SDL_GPURenderPass) (* SDL_GPUGraphicsPipeline)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUBuffer
  (define-foreign-procedure SDL_CreateGPUBuffer ((* SDL_GPUDevice) (* SDL_GPUBufferCreateInfo)) (* SDL_GPUBuffer))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUBuffer
  (define-foreign-procedure SDL_ReleaseGPUBuffer ((* SDL_GPUDevice) (* SDL_GPUBuffer)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUTransferBuffer
  (define-foreign-procedure SDL_CreateGPUTransferBuffer ((* SDL_GPUDevice) (* SDL_GPUTransferBufferCreateInfo)) (* SDL_GPUTransferBuffer))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUTransferBuffer
  (define-foreign-procedure SDL_ReleaseGPUTransferBuffer ((* SDL_GPUDevice) (* SDL_GPUTransferBuffer)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_MapGPUTransferBuffer
  (define-foreign-procedure SDL_MapGPUTransferBuffer ((* SDL_GPUDevice) (* SDL_GPUTransferBuffer) bool) void*)

  ; https://wiki.libsdl.org/SDL3/SDL_UnmapGPUTransferBuffer
  (define-foreign-procedure SDL_UnmapGPUTransferBuffer ((* SDL_GPUDevice) (* SDL_GPUTransferBuffer)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_BeginGPUCopyPass
  (define-foreign-procedure SDL_BeginGPUCopyPass ((* SDL_GPUCommandBuffer)) (* SDL_GPUCopyPass))

  ; https://wiki.libsdl.org/SDL3/SDL_EndGPUCopyPass
  (define-foreign-procedure SDL_EndGPUCopyPass ((* SDL_GPUCopyPass)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_UploadToGPUBuffer
  (define-foreign-procedure SDL_UploadToGPUBuffer ((* SDL_GPUCopyPass) (* SDL_GPUTransferBufferLocation) (* SDL_GPUBufferRegion) bool) void)

  ; https://wiki.libsdl.org/SDL3/SDL_BindGPUVertexBuffers
  (define-foreign-procedure SDL_BindGPUVertexBuffers ((* SDL_GPURenderPass) unsigned-32 (* SDL_GPUBufferBinding) unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_BindGPUIndexBuffer
  (define-foreign-procedure SDL_BindGPUIndexBuffer ((* SDL_GPURenderPass) (* SDL_GPUBufferBinding) SDL_GPUIndexElementSize) void)

  ; https://wiki.libsdl.org/SDL3/SDL_DrawGPUPrimitives
  (define-foreign-procedure SDL_DrawGPUPrimitives ((* SDL_GPURenderPass) unsigned-32 unsigned-32 unsigned-32 unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_DrawGPUIndexedPrimitives
  (define-foreign-procedure SDL_DrawGPUIndexedPrimitives ((* SDL_GPURenderPass) unsigned-32 unsigned-32 unsigned-32 integer-32 unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_DrawGPUIndexedPrimitivesIndirect
  (define-foreign-procedure SDL_DrawGPUIndexedPrimitivesIndirect ((* SDL_GPURenderPass) (* SDL_GPUBuffer) unsigned-32 unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_PushGPUVertexUniformData
  (define-foreign-procedure SDL_PushGPUVertexUniformData ((* SDL_GPUCommandBuffer) unsigned-32 u8* unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUTexture
  (define-foreign-procedure SDL_CreateGPUTexture ((* SDL_GPUDevice) (* SDL_GPUTextureCreateInfo)) (* SDL_GPUTexture))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUTexture
  (define-foreign-procedure SDL_ReleaseGPUTexture ((* SDL_GPUDevice) (* SDL_GPUTexture)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_UploadToGPUTexture
  (define-foreign-procedure SDL_UploadToGPUTexture ((* SDL_GPUCopyPass) (* SDL_GPUTextureTransferInfo) (* SDL_GPUTextureRegion) bool) void)

  ; https://wiki.libsdl.org/SDL3/SDL_CreateGPUSampler
  (define-foreign-procedure SDL_CreateGPUSampler ((* SDL_GPUDevice) (* SDL_GPUSamplerCreateInfo)) (* SDL_GPUSampler))

  ; https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUSampler
  (define-foreign-procedure SDL_ReleaseGPUSampler ((* SDL_GPUDevice) (* SDL_GPUSampler)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_BindGPUFragmentSamplers
  (define-foreign-procedure SDL_BindGPUFragmentSamplers ((* SDL_GPURenderPass) unsigned-32 (* SDL_GPUTextureSamplerBinding) unsigned-32) void)

  ; https://wiki.libsdl.org/SDL3/SDL_GenerateMipmapsForGPUTexture
  (define-foreign-procedure SDL_GenerateMipmapsForGPUTexture ((* SDL_GPUCommandBuffer) (* SDL_GPUTexture)) void)

  ; https://wiki.libsdl.org/SDL3/FrontPage
  (define (load-sdl3-shared-object)
    (load-shared-object "libSDL3.so")
    (assert (foreign-entry? "SDL_Init"))
    (assert (foreign-entry? "SDL_Quit"))
    (assert (foreign-entry? "SDL_CreateWindow"))
    (assert (foreign-entry? "SDL_DestroyWindow"))
    (assert (foreign-entry? "SDL_PollEvent"))
    (assert (foreign-entry? "SDL_SetWindowRelativeMouseMode"))
    (assert (foreign-entry? "SDL_WarpMouseInWindow"))
    (assert (foreign-entry? "SDL_GetError"))
    (assert (foreign-entry? "SDL_GetTicks"))
    (assert (foreign-entry? "SDL_CreateGPUDevice"))
    (assert (foreign-entry? "SDL_DestroyGPUDevice"))
    (assert (foreign-entry? "SDL_ClaimWindowForGPUDevice"))
    (assert (foreign-entry? "SDL_ReleaseWindowFromGPUDevice"))
    (assert (foreign-entry? "SDL_GetWindowSizeInPixels"))
    (assert (foreign-entry? "SDL_AcquireGPUCommandBuffer"))
    (assert (foreign-entry? "SDL_SubmitGPUCommandBuffer"))
    (assert (foreign-entry? "SDL_WaitAndAcquireGPUSwapchainTexture"))
    (assert (foreign-entry? "SDL_BeginGPURenderPass"))
    (assert (foreign-entry? "SDL_EndGPURenderPass"))
    (assert (foreign-entry? "SDL_GetGPUSwapchainTextureFormat"))
    (assert (foreign-entry? "SDL_CreateGPUShader"))
    (assert (foreign-entry? "SDL_ReleaseGPUShader"))
    (assert (foreign-entry? "SDL_CreateGPUGraphicsPipeline"))
    (assert (foreign-entry? "SDL_ReleaseGPUGraphicsPipeline"))
    (assert (foreign-entry? "SDL_BindGPUGraphicsPipeline"))
    (assert (foreign-entry? "SDL_CreateGPUBuffer"))
    (assert (foreign-entry? "SDL_ReleaseGPUBuffer"))
    (assert (foreign-entry? "SDL_CreateGPUTransferBuffer"))
    (assert (foreign-entry? "SDL_ReleaseGPUTransferBuffer"))
    (assert (foreign-entry? "SDL_MapGPUTransferBuffer"))
    (assert (foreign-entry? "SDL_UnmapGPUTransferBuffer"))
    (assert (foreign-entry? "SDL_BeginGPUCopyPass"))
    (assert (foreign-entry? "SDL_EndGPUCopyPass"))
    (assert (foreign-entry? "SDL_UploadToGPUBuffer"))
    (assert (foreign-entry? "SDL_BindGPUVertexBuffers"))
    (assert (foreign-entry? "SDL_BindGPUIndexBuffer"))
    (assert (foreign-entry? "SDL_DrawGPUPrimitives"))
    (assert (foreign-entry? "SDL_DrawGPUIndexedPrimitives"))
    (assert (foreign-entry? "SDL_DrawGPUIndexedPrimitivesIndirect"))
    (assert (foreign-entry? "SDL_PushGPUVertexUniformData"))
    (assert (foreign-entry? "SDL_CreateGPUTexture"))
    (assert (foreign-entry? "SDL_ReleaseGPUTexture"))
    (assert (foreign-entry? "SDL_UploadToGPUTexture"))
    (assert (foreign-entry? "SDL_CreateGPUSampler"))
    (assert (foreign-entry? "SDL_ReleaseGPUSampler"))
    (assert (foreign-entry? "SDL_BindGPUFragmentSamplers"))
    (assert (foreign-entry? "SDL_GenerateMipmapsForGPUTexture"))))
