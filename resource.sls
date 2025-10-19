#!chezscheme

(library (resource)
  (export resource
          resource?
          dispose
          use)

  (import (chezscheme))

  (define-record-type resource
    [fields dispose])

  (define (dispose resource)
    (cond [(resource? resource) (force (resource-dispose resource))]
          [(ftype-pointer? resource) (foreign-free (ftype-pointer-address resource))]))

  (define-syntax (use code)
    (syntax-case code ()
      [(_ () body body* ...) #'(let () body body* ...)]
      [(_ ([var+ acquire+] ...) body body* ...)
        (with-syntax ([(rav+ ...) (reverse #'(var+ ...))])
          #'(let* ([var+ acquire+] ...)
              (let ([result (let () body body* ...)])
                (dispose rav+) ...
                result)))])))
