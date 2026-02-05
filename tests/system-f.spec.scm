#!chezscheme

(import (chezscheme)
        (system-f)
        (dbg))

(assert (not (type>= 4 5)))

(let ([number-type (make-new-type 'Number #f (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))) #f)])
  (assert (equal? (type>= number-type 5)
                  (make-type-unification-state)))

  (assert (equal? (type>= number-type number-type)
                  (make-type-unification-state)))

  (assert (equal? (type>= number-type
                          (make-new-type 'Number #f #f #f))
                  (make-type-unification-state))))
