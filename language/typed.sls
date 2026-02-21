#!chezscheme

(library (language typed)
  (export :
          define-typed-syntax
          let)

  (import (chezscheme)
          (language typed core)
          (dbg))

  (define-typed-syntax (let target-type code)
    (syntax-case code ()
      [(_ ([var* binding*] ...) body* ... body)
        (begin
          (unless (null? #'([var* binding*] ...)) todo)
          (unless (null? #'(body* ...)) todo)
          (let-values ([(body-output state) (expand-typed-expression target-type #'body)])
            (values #`(let () #,body-output) state)))]
      [(_ ...) (syntax-error code "expected (let ([var* binding*] ...) body* ... body) but got")])))
