#!chezscheme

(import (chezscheme)
        (prefix (unification) unification:)
        (system-f)
        (dbg))

(print-gensym 'pretty)

(assert (not (type>= 4 5 (unification:make-state))))

(assert (unification:state? (type>= 5 5 (unification:make-state))))

(let ([number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))])
  (assert (unification:state? (type>= number-type 5 (unification:make-state))))

  (assert (unification:state? (type>= number-type number-type (unification:make-state))))

  (assert (unification:state? (type>= number-type
                                      (make-new-type 'Number (lambda (#:_) #f))
                                      (unification:make-state)))))

(let ([number-type (make-new-type 'Number (lambda (#:_) #f))])
  (assert (unification:state? (type>= number-type number-type (unification:make-state)))))

(let ([string-type (make-new-type 'String (lambda (t) (or (string? t) (and (new-type? t) (eq? (new-type-identifier t) 'String)))))]
      [number-type (make-new-type 'Number (lambda (t) (or (number? t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))))]
      [positive-type
        (make-new-type 'Positive
          (lambda (t) (cond [(number? t) (positive? t)]
                            [(new-type? t) (eq? (new-type-identifier t) 'Positive)]
                            [else #f]))
          `[is-subtype-of . ,(lambda (t) (and (new-type? t) (eq? (new-type-identifier t) 'Number)))])])
  (assert (unification:state? (type>= number-type 5 (unification:make-state))))

  (assert (unification:state? (type>= string-type "hello" (unification:make-state))))

  (assert (unification:state? (type>= number-type number-type (unification:make-state))))

  (assert (not (type>= positive-type number-type (unification:make-state))))

  (assert (unification:state? (type>= number-type positive-type (unification:make-state))))

  (assert (not (type>= string-type positive-type (unification:make-state))))
  (assert (not (type>= positive-type string-type (unification:make-state))))

  (assert (unification:state? (type>= positive-type 5 (unification:make-state))))

  (assert (not (type>= positive-type 0 (unification:make-state))))
  (assert (not (type>= positive-type -4 (unification:make-state)))))

(assert (not (equal? (make-nom-type 'x) (make-nom-type 'x))))
(assert (not (type>= (make-nom-type 'x) (make-nom-type 'x) (unification:make-state))))

(let ([x (make-nom-type 'x)])
  (assert (unification:state? (type>= x x (unification:make-state)))))
