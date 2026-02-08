#!chezscheme

(import (chezscheme)
        (system-f)
        (dbg))

(print-gensym 'pretty)

(assert (not (type>= 4 5)))

(assert (type-unification-state? (type>= 5 5)))

(let ([number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))])
  (assert (type-unification-state? (type>= number-type 5)))

  (assert (type-unification-state? (type>= number-type number-type)))

  (assert (type-unification-state? (type>= number-type
                          (make-new-type 'Number (lambda (#:_) #f))))))

(let ([number-type (make-new-type 'Number (lambda (#:_) #f))])
  (assert (type-unification-state? (type>= number-type number-type))))

(let ([string-type (make-new-type 'String (lambda (t) (or (string? t) (and (new-type? t) (eq? (new-type-identifier t) 'String)))))]
      [number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))]
      [positive-type
        (make-new-type 'Positive
          (lambda (t) (cond [(number? t) (positive? t)]
                            [(new-type? t) (eq? (new-type-identifier t) 'Positive)]
                            [else #f]))
          `[is-subtype-of . ,(lambda (t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))])])
  (assert (type-unification-state? (type>= number-type 5)))

  (assert (type-unification-state? (type>= string-type "hello")))

  (assert (type-unification-state? (type>= number-type number-type)))

  (assert (not (type>= positive-type number-type)))

  (assert (type-unification-state? (type>= number-type positive-type)))

  (assert (not (type>= string-type positive-type)))
  (assert (not (type>= positive-type string-type)))

  (assert (type-unification-state? (type>= positive-type 5)))

  (assert (not (type>= positive-type 0)))
  (assert (not (type>= positive-type -4))))

(assert (not (equal? (make-nom-type 'x) (make-nom-type 'x))))
(assert (not (type>= (make-nom-type 'x) (make-nom-type 'x))))

(let ([x (make-nom-type 'x)])
  (assert (type-unification-state? (type>= x x))))
