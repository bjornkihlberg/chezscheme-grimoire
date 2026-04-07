#!chezscheme

(import (chezscheme)
        (logic types)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'make-type-variable))
            (assert (equal? (condition-message e) "expected (symbol? identifier) but got ~s"))
            (assert (equal? (condition-irritants e) '("t")))]
          [else (raise e)])
  (make-type-variable "t")
  (assert #f))

(let ([x (make-type-variable)])
  (assert (cell? x))
  (assert (not (unbound? (cell-state x))))
  (assert (unbound-type? (cell-state x))))
