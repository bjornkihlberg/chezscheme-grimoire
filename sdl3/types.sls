#!chezscheme

(library (sdl3 types)
  (export make-window
          window?
          make-device
          device?)

  (import (chezscheme))

  ; https://wiki.libsdl.org/SDL3/SDL_Window
  (meta define-record-type window
    [fields identifier]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(identifier) (new identifier)]))])

  ; https://wiki.libsdl.org/SDL3/SDL_GPUDevice
  (meta define-record-type device
    [fields identifier]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(identifier) (new identifier)]))])

  (meta eval-when (eval)
    (record-writer (record-type-descriptor window)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#<window")
        (cond [(window-identifier r) =>
                (lambda (x) (put-char textual-output-port #\space)
                            (wr x textual-output-port))])
        (put-char textual-output-port #\>)))

    (record-writer (record-type-descriptor device)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#<device")
        (cond [(device-identifier r) =>
                (lambda (x) (put-char textual-output-port #\space)
                            (wr x textual-output-port))])
        (put-char textual-output-port #\>)))))
