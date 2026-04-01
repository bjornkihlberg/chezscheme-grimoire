#!chezscheme

(import (chezscheme)
        (language types core)
        (hash-map)
        (hash-set)
        (tests generator)
        (dbg))

(print-gensym 'pretty)

(define (gen-unique-nominal-type upper-parameters lower-parameters)
  (lambda () (make-nominal-type (gensym) upper-parameters lower-parameters)))

(random-seed 1234567)

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 10 (fx1- i)])
      ((fxzero? i))
    (let* ([t (force (gen-unique-nominal-type '() '()))] [state (type>= t t)])
      (assert (state? state))
      (assert (zero? (hash-map-size (state-constraints state)))))))
