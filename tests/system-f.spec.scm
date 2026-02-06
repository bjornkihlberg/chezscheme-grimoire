#!chezscheme

(import (chezscheme)
        (system-f)
        (dbg))

(assert (not (type>= 4 5)))

(assert (equal? (type>= 5 5)
                (make-type-unification-state)))

(let ([number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))])
  (assert (equal? (type>= number-type 5)
                  (make-type-unification-state)))

  (assert (equal? (type>= number-type number-type)
                  (make-type-unification-state)))

  (assert (equal? (type>= number-type
                          (make-new-type 'Number (lambda (#:_) #f)))
                  (make-type-unification-state))))

(let ([number-type (make-new-type 'Number (lambda (#:_) #f))])
  (assert (equal? (type>= number-type number-type)
                  (make-type-unification-state))))

(let ([string-type (make-new-type 'String (lambda (t) (or (string? t) (and (new-type? t) (eq? (new-type-identifier t) 'String)))))]
      [number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))]
      [positive-type
        (make-new-type 'Positive
          (lambda (t) (cond [(number? t) (positive? t)]
                            [(new-type? t) (eq? (new-type-identifier t) 'Positive)]
                            [else #f]))
          `[is-subtype-of . ,(lambda (t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))])])
  (assert (equal? (type>= number-type 5)
                  (make-type-unification-state)))

  (assert (equal? (type>= string-type "hello")
                  (make-type-unification-state)))

  (assert (equal? (type>= number-type number-type)
                  (make-type-unification-state)))

  (assert (not (type>= positive-type number-type)))

  (assert (equal? (type>= number-type positive-type)
                  (make-type-unification-state)))

  (assert (not (type>= string-type positive-type)))
  (assert (not (type>= positive-type string-type)))

  (assert (equal? (type>= positive-type 5)
                  (make-type-unification-state)))

  (assert (not (type>= positive-type 0)))
  (assert (not (type>= positive-type -4))))

(assert (not (equal? (make-nom-type 'x) (make-nom-type 'x))))
(assert (not (type>= (make-nom-type 'x) (make-nom-type 'x))))

(let ([x (make-nom-type 'x)])
  (assert (equal? x x))
  (assert (equal? (type>= x x)
                  (make-type-unification-state))))
