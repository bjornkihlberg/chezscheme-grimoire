#!chezscheme

(import (chezscheme)
        (type-checking core)
        (dbg))

(:- (print-gensym 'pretty)
    #'(begin))

(define-data-type int integer?)
(define-data-type str string?)

(:- (assert (type? int))
    (assert (type>=? int int))
    (assert (type>=? int 4.0))
    (assert (not (type>=? int 4.1)))
    (assert (not (type>=? 4.0 int)))
    #'(begin))

(define-typed (f [x string])
  (:- (assert (type>=? (type-of #'x) string))
      #'(+ x 3)))

(assert (equal? (f 7) 10))
