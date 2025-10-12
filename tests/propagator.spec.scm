#!chezscheme

(import (chezscheme)
        (propagator)
        (amb))

(define (reducer message state)
  (if state
      (values #f message)
      (values #t message)))

(let ([c0 (cell #f reducer)]
      [c1 (cell #f reducer)])
  (cell-watch! c0 (lambda (data) (cell-message! c1 (add1 data))))
  (cell-watch! c1 (lambda (data) (cell-message! c0 (sub1 data))))
  (assert (not (observe c0)))
  (assert (not (observe c1)))
  (let ([x (amb 'c0 'c1 #f)])
    (assert (not (observe c0)))
    (assert (not (observe c1)))
    (when x
      (case x
        [c0 (cell-message! c0 8)
            (assert (= (observe c0) 8))
            (assert (= (observe c1) 9))]
        [c1 (cell-message! c1 8)
            (assert (= (observe c0) 7))
            (assert (= (observe c1) 8))])
      (amb))
    (assert (not (observe c0)))
    (assert (not (observe c1)))))
