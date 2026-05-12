#!chezscheme

(import (chezscheme)
        (unification types)
        (prefix (unification core) core:)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(random-seed 1234567)

(define (gen:program instructions)
  (let ([gen:instructions (apply gen:shuffle instructions)])
    (lambda ()
      (fold-left
        (lambda (program instruction) (lambda (state) (instruction (program state))))
        (lambda (state) state)
        (force gen:instructions)))))

(define-record-type my-type
  [parent core:type]
  [protocol (lambda (new) (new))])

(define test-type (make-my-type))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'default-type-predicate))
            (assert (equal? (condition-message e) "unknown type ~s"))
            (assert (equal? (condition-irritants e) (list test-type)))]
          [else (raise e)])
  (default-type-predicate test-type 55 core:initial-state)
  (assert #f))

(define gen:symbol (apply gen:elem-of (map (~~> (gensym "sym")) (iota 50))))

(define gen:atomic-value
  (gen:one-of
    (gen:elem-of '() #t #f)
    gen:char
    (gen:string 5)
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(define (gen:type> type)
  (cond [(eq? type pair-type) (lambda () (cons (force gen:atomic-value) (force gen:atomic-value)))]
        [(eq? type symbol-type gen:symbol)]
        [(eq? type char-type) gen:char]
        [(eq? type string-type) (gen:string 5)]
        [(eq? type positive-float-type) (gen:flonum 0.001 1000.0)]
        [(eq? type negative-float-type) (gen:flonum -1000.0 -0.001)]
        [(eq? type positive-integer-type) (gen:fixnum 1 1000)]
        [(eq? type negative-integer-type) (gen:fixnum -1000 -1)]
        [(vector-type? type)
          (case (vector-type-label type)
            [vector (lambda () (list->vector (force (gen:list-of (or (vector-type-size type) (random 5)) gen:atomic-value))))]
            [fixnum (lambda () (list->fxvector (force (gen:list-of (or (vector-type-size type) (random 5)) (gen:fixnum -1000 1000)))))]
            [flonum (lambda () (list->fxvector (force (gen:list-of (or (vector-type-size type) (random 5)) (gen:flonum -1000.0 1000.0)))))]
            [byte (lambda () (u8-list->bytevector (force (gen:list-of (or (vector-type-size type) (random 5)) (gen:fixnum 0 256)))))]
            [else (assert #f)])]
        [else (assert #f)]))

(define gen:opaque-type
  (gen:elem-of
    pair-type
    symbol-type
    char-type
    string-type
    positive-float-type
    negative-float-type
    positive-integer-type
    negative-integer-type))

(define gen:vector-type
  (case-lambda
    [()
      (gen:one-of
          (lambda () (generic-vector-type))
          (lambda () (bytevector-type))
          (lambda () (fxvector-type))
          (lambda () (flvector-type)))]
    [(size)
      (gen:one-of
        (lambda () (generic-vector-type size))
        (lambda () (bytevector-type size))
        (lambda () (fxvector-type size))
        (lambda () (flvector-type size)))]))

(define gen:base-type
  (gen:one-of
    gen:opaque-type
    (gen:vector-type)
    (lambda () (force (gen:vector-type (force (gen:fixnum 0 10)))))))
