#!chezscheme

(library (static-prelude)
  (export define-type
          check-type)

  (import (chezscheme)
          (prefix (static-analysis) core:)
          (static-types))

  (define-syntax (define-type code)
    (syntax-case code ()
      [(_ (name id sub-type . arguments) body body* ...)
        (with-syntax ([name::type-id (datum->syntax #'name (gensym (symbol->string (datum name))))])
          #`(begin
              (define-syntax id (identifier-syntax 'name::type-id))
              (meta define #,(if (null? (syntax->list #'arguments)) #'name #'(name . arguments))
                (make-type id (list . arguments)
                  (lambda (sub-type)
                    (when (core:dynamic-input? sub-type) (assertion-violationf id "dynamic input ~s can never be a type" sub-type))
                    body body* ...)))))]))

  (meta define check-type
    (case-lambda
      [(type expression) (check-type #f type expression)]
      [(nth type expression)
        (unless (type>=? type (type-of expression))
          (syntax-case (core:where) ()
            [(stx* ...) nth
              (let ([stxs #'(stx* ...)])
                (unless (and (integer? nth) (exact? nth) (nonnegative? nth))
                  (assertion-violationf 'check-type "expected valid index nth but got ~s" nth))
                (unless (< nth (length stxs))
                  (syntax-violation 'check-type (format "nth = ~s out of bounds for form" nth) (core:where)))
                (syntax-violation
                  (or (core:who) 'check-type)
                  (format "expected type of expression to be ~s but got" type)
                  (core:where)
                  (list-ref stxs nth)))]
            [stx
              (syntax-violation
                (or (core:who) 'check-type)
                (format "expected type of expression to be ~s but got ~s in" type expression)
                #'stx)]))]))

  (export bool)
  (define-type (bool bool-type-id sub-type)
    (if (type? sub-type)
        (eq? (type-identifier sub-type) bool-type-id)
        (boolean? sub-type)))

  (export str)
  (define-type (str str-type-id sub-type)
    (if (type? sub-type)
        (eq? (type-identifier sub-type) str-type-id)
        (string? sub-type)))

  (export positive-integer)
  (define-type (positive-integer positive-integer-type-id sub-type)
    (if (type? sub-type)
        (eq? (type-identifier sub-type) positive-integer-type-id)
        (and (integer? sub-type) (exact? sub-type) (positive? sub-type))))

  (export negative-integer)
  (define-type (negative-integer negative-integer-type-id sub-type)
    (if (type? sub-type)
        (eq? (type-identifier sub-type) negative-integer-type-id)
        (and (integer? sub-type) (exact? sub-type) (negative? sub-type))))

  (export nonnegative-integer)
  (define-type (nonnegative-integer nonnegative-integer-type-id sub-type)
    (if (type? sub-type)
        (or (eq? (type-identifier sub-type) nonnegative-integer-type-id)
            (eq? (type-identifier sub-type) positive-integer-type-id))
        (and (integer? sub-type) (exact? sub-type) (nonnegative? sub-type))))

  (export nonpositive-integer)
  (define-type (nonpositive-integer nonpositive-integer-type-id sub-type)
    (if (type? sub-type)
        (or (eq? (type-identifier sub-type) nonpositive-integer-type-id)
            (eq? (type-identifier sub-type) negative-integer-type-id))
        (and (integer? sub-type) (exact? sub-type) (nonpositive? sub-type))))

  (export nonzero-integer)
  (define-type (nonzero-integer nonzero-integer-type-id sub-type)
    (if (type? sub-type)
        (or (eq? (type-identifier sub-type) nonzero-integer-type-id)
            (eq? (type-identifier sub-type) negative-integer-type-id)
            (eq? (type-identifier sub-type) positive-integer-type-id))
        (and (integer? sub-type) (exact? sub-type) (not (zero? sub-type))))))
