#!chezscheme

(library (sdl3 window core)
  (export load-sdl3-shared-object

          SDL_Window
          SDL_GPUDevice
          SDL_GPUCommandBuffer
          SDL_GPUTexture
          SDL_GPURenderPass
          SDL_GPUTexture*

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
          SDL_ClaimWindowForGPUDevice
          SDL_ReleaseWindowFromGPUDevice
          SDL_GetWindowSizeInPixels
          SDL_AcquireGPUCommandBuffer
          SDL_SubmitGPUCommandBuffer
          SDL_WaitAndAcquireGPUSwapchainTexture
          SDL_BeginGPURenderPass
          SDL_EndGPURenderPass
          SDL_GetGPUSwapchainTextureFormat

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

          SDL_GPULoadOp
          SDL_GPU_LOADOP_LOAD
          SDL_GPU_LOADOP_CLEAR
          SDL_GPU_LOADOP_DONT_CARE

          SDL_GPUStoreOp
          SDL_GPU_STOREOP_STORE
          SDL_GPU_STOREOP_DONT_CARE
          SDL_GPU_STOREOP_RESOLVE
          SDL_GPU_STOREOP_RESOLVE_AND_STORE

          SDL_Event
          SDL_FColor

          SDL_GPUColorTargetInfo
          SDL_GPUDepthStencilTargetInfo)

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

  ; https://wiki.libsdl.org/SDL3/SDL_GPUTexture
  (define-ftype SDL_GPUTexture (struct))

  ; https://wiki.libsdl.org/SDL3/SDL_GPURenderPass
  (define-ftype SDL_GPURenderPass (struct))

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

  ; https://wiki.libsdl.org/SDL3/SDL_WindowID
  (define-ftype SDL_WindowID unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardID
  (define-ftype SDL_KeyboardID unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_MouseID
  (define-ftype SDL_MouseID unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonFlags
  (define-ftype SDL_MouseButtonFlags
    (bits [left-button unsigned 1]
          [middle-button unsigned 1]
          [right-button unsigned 1]
          [x1-button unsigned 1]
          [x2-button unsigned 1]
          [_ unsigned 27]))

  ; https://wiki.libsdl.org/SDL3/SDL_Scancode
  (define-ftype SDL_Scancode unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_Keycode
  (define-ftype SDL_Keycode unsigned-32)

  ; https://wiki.libsdl.org/SDL3/SDL_Keymod
  (define-ftype SDL_Keymod unsigned-16)

  ; https://wiki.libsdl.org/SDL3/SDL_KeyboardEvent
  (define-ftype SDL_KeyboardEvent
    (struct [type      SDL_EventType]
            [reserved  unsigned-32]
            [timestamp unsigned-64]
            [windowID  SDL_WindowID]
            [which     SDL_KeyboardID]
            [scancode  SDL_Scancode]
            [key       SDL_Keycode]
            [mod       SDL_Keymod]
            [raw       unsigned-16]
            [down      unsigned-8]
            [repeat    unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseMotionEvent
  (define-ftype SDL_MouseMotionEvent
    (struct [type      SDL_EventType]
            [reserved  unsigned-32]
            [timestamp unsigned-64]
            [windowID  SDL_WindowID]
            [which     SDL_MouseID]
            [state     SDL_MouseButtonFlags]
            [x         float]
            [y         float]
            [xrel      float]
            [yrel      float]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseButtonEvent
  (define-ftype SDL_MouseButtonEvent
    (struct [type      SDL_EventType]
            [reserved  unsigned-32]
            [timestamp unsigned-64]
            [windowID  SDL_WindowID]
            [which     SDL_MouseID]
            [button    unsigned-8]
            [down      unsigned-8]
            [clicks    unsigned-8]
            [_         unsigned-8]
            [x         float]
            [y         float]))

  ; https://wiki.libsdl.org/SDL3/SDL_MouseWheelEvent
  (define-ftype SDL_MouseWheelEvent
    (struct [type      SDL_EventType]
            [reserved  unsigned-32]
            [timestamp unsigned-64]
            [windowID  SDL_WindowID]
            [which     SDL_MouseID]
            [x         float]
            [y         float]
            [direction unsigned-32]
            [mouse_x   float]
            [mouse_y   float]))

  ; https://wiki.libsdl.org/SDL3/SDL_Event
  (define-ftype SDL_Event
    (union
      [type    SDL_EventType]
      [key     SDL_KeyboardEvent]
      [motion   SDL_MouseMotionEvent]
      [button   SDL_MouseButtonEvent]
      [wheel    SDL_MouseWheelEvent]
      [padding (array 128 unsigned-8)]))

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
    (struct [texture               (* SDL_GPUTexture)]
            [mip_level             unsigned-32]
            [layer_or_depth_plane  unsigned-32]
            [clear_color           SDL_FColor]
            [load_op               SDL_GPULoadOp]
            [store_op              SDL_GPULoadOp]
            [resolve_texture       (* SDL_GPUTexture)]
            [resolve_mip_level     unsigned-32]
            [resolve_layer         unsigned-32]
            [cycle                 bool]
            [cycle_resolve_texture bool]
            [_                     unsigned-8]
            [_                     unsigned-8]))

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDepthStencilTargetInfo
  (define-ftype SDL_GPUDepthStencilTargetInfo
    (struct [texture               (* SDL_GPUTexture)]
            [clear_depth           float]
            [load_op               SDL_GPULoadOp]
            [store_op              SDL_GPUStoreOp]
            [stencil_load_op       SDL_GPULoadOp]
            [stencil_store_op      SDL_GPUStoreOp]
            [cycle                 bool]
            [clear_stencil         unsigned-8]
            [mip_level             unsigned-8]
            [layer                 unsigned-8]))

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

  (define-ftype SDL_GPUTexture* (* SDL_GPUTexture))

  ; https://wiki.libsdl.org/SDL3/SDL_WaitAndAcquireGPUSwapchainTexture
  (define-foreign-procedure SDL_WaitAndAcquireGPUSwapchainTexture ((* SDL_GPUCommandBuffer) (* SDL_Window) (* SDL_GPUTexture*) uptr uptr) bool)

  ; https://wiki.libsdl.org/SDL3/SDL_BeginGPURenderPass
  (define-foreign-procedure SDL_BeginGPURenderPass ((* SDL_GPUCommandBuffer) (* SDL_GPUColorTargetInfo) unsigned-32 (* SDL_GPUDepthStencilTargetInfo)) (* SDL_GPURenderPass))

  ; https://wiki.libsdl.org/SDL3/SDL_EndGPURenderPass
  (define-foreign-procedure SDL_EndGPURenderPass ((* SDL_GPURenderPass)) void)

  ; https://wiki.libsdl.org/SDL3/SDL_GetGPUSwapchainTextureFormat
  (define-foreign-procedure SDL_GetGPUSwapchainTextureFormat ((* SDL_GPUDevice) (* SDL_Window)) SDL_GPUTextureFormat)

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
    (assert (foreign-entry? "SDL_GetGPUSwapchainTextureFormat"))))
