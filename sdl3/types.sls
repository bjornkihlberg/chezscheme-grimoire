#!chezscheme

(library (sdl3 types)
  (export make-window
          window?)

  (import (chezscheme))

  ; https://wiki.libsdl.org/SDL3/SDL_Window
  (meta define-record-type window
    [fields identifier]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(identifier) (new identifier)]))])

  (meta eval-when (eval)
    (record-writer (record-type-descriptor window)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#<window")
        (cond [(window-identifier r) => (lambda (x) (put-char textual-output-port #\space)
                                                    (wr x textual-output-port))])
        (put-char textual-output-port #\>)))))
