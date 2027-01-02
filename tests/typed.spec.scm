#!chezscheme

(import (chezscheme)
        (typed core)
        (dbg))

(define (type-check obj . objs)
  (eval  `(let ()
            (import-only  (chezscheme)
                          (typed))
            ,obj
            ,@objs)))

(assert (equal? (type-check '(: Real (: Int 5)))
                5))

(let ([expr (syntax->annotation #'(: Int (: Real 5)))])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-message e)
                                "~a is not a supertype of ~a in"))
              (assert (equal? (condition-irritants e)
                              '("Int" "Real")))])
    (type-check expr)
    (assert #f)))
