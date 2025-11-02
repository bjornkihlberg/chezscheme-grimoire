#!chezscheme

(library (static-prelude)
  (export define-type)

  (import (chezscheme)
          (static-types))

  (define-syntax (define-type code)
    (syntax-case code ()
      [(_ (name id sub-type . arguments) body body* ...)
        (with-syntax ([name::type-id (datum->syntax #'name (gensym (string->symbol (string (symbol->string (datum name)) "::type-id"))))])
          #`(begin
              (define-syntax id (identifier-syntax 'name::type-id))
              (meta define #,(if (null? #'arguments) #'name #'(name . arguments))
                (make-type id arguments
                  (lambda (sub-type)
                    (when (dynamic-input? sub-type) (assertion-violationf id "dynamic input ~s can never be a type" sub-type))
                    body body* ...)))))]))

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
