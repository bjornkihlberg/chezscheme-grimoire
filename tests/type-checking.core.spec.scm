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

(assert (equal? (type-check str "hello") "hello"))
(assert (equal? (type-check int (type-check int 55)) 55))

(define-typed (f [x str])
  (* (type-check str x) 3))

(assert (equal? (f 4) 12))
