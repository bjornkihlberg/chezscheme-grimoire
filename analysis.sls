#!chezscheme

(library (analysis)
  (export)

  (import (chezscheme)
          (dbg))

  (meta define rho (make-parameter #f))

  (meta define (code->something code)
    (define lookup (or (rho) (lambda #:_ #f)))
    (syntax-case code ()
      [()                     todo]
      [(e e* ...)
        (cond [(free-identifier=? #'e #'if)     todo]
              [(free-identifier=? #'e #'let)    todo]
              [(free-identifier=? #'e #'letrec) todo]
              [(free-identifier=? #'e #'lambda) todo]
              [else                             todo])]
      [(e e* ... . es)        todo]
      [#(e* ...)              todo]
      [e  (if (identifier? #'e)
              todo
              (let ([x (datum e)])
                (cond [(number? x)        todo]
                      [(boolean? x)       todo]
                      [(char? x)          todo]
                      [(string? x)        todo]
                      [(bytevector? x)    todo]
                      [(fxvector? x)      todo]
                      [(flvector? x)      todo]
                      [else (dbg x) (assert-unreachable)])))]))

  #; (meta eval-when (eval)
    (code->something #'())))
