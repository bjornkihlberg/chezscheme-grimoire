#!chezscheme

; TODO base types
; DONE - symbol type
; TODO - number type
; TODO - char type
; TODO - string type
; TODO - boolean type
; TODO - list type?
; TODO - vector type
; TODO - fxvector type
; TODO - flvector type
; TODO - bytevector type
; TODO not type
;       use imply to negate or a more complicated type?
;       imply will always work with everything but the type can't be inspected directly
;       an imply with a type negation can't be triggered except when another type has been determined
; TODO union type

(library (unification types)
  (export default-type-unifier
          default-type-predicate
          symbol-type
          gensym-symbol-type
          nongensym-symbol-type)

  (import (chezscheme)
          (unification core)
          (dbg))

  (define-syntax unbound (identifier-syntax '#:unbound))

  (define (unbound? x) (eq? x unbound))

  (module (make-symbol-type symbol-type? symbol-type-gensym?)
    (define-record-type symbol-type
      [parent type]
      [fields gensym?]
      [protocol (lambda (new)
                  (rec make-symbol-type
                    (case-lambda
                      [() (make-symbol-type unbound)]
                      [(gensym?)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (or (unbound? gensym?)
                                                  (boolean? gensym?)))])
                        (force method-initialization)
                        ((new) gensym?)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor symbol-type)
                      (lambda (a b e?) (e? (symbol-type-gensym? a) (symbol-type-gensym? b))))))))

  (define symbol-type (make-symbol-type))
  (define gensym-symbol-type (make-symbol-type #t))
  (define nongensym-symbol-type (make-symbol-type #f))

  (define (default-type-unifier t0 t1)
    (cond [(and (symbol-type? t0) (symbol-type? t1))
            (cond [(unbound? (symbol-type-gensym? t0)) t1]
                  [(unbound? (symbol-type-gensym? t1)) t0]
                  [else (meta-cond [(fx= (debug-level) 3)
                                      (assert (boolean? (symbol-type-gensym? t0)))
                                      (assert (boolean? (symbol-type-gensym? t1)))])
                        (and (equal? t0 t1) t0)])]
          [else #f]))

  (define (default-type-predicate t x)
    (meta-cond [(fx= (debug-level) 3) (assert (type? t))])
    (cond [(symbol-type? t)
            (and (symbol? x)
              (or (unbound? (symbol-type-gensym? t))
                  (if (symbol-type-gensym? t)
                      (gensym? x)
                      (not (gensym? x)))))]
          [else (assertion-violationf 'default-type-predicate "unknown type ~s" t)])))
