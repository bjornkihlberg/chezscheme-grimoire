#!chezscheme

(library (language typed core)
  (export type-condition?
          type-error
          write-type)

  (import (chezscheme)
          (static-analysis type-checker simple)
          (dbg))

  (define-condition-type &type &condition make-type-condition type-condition?)

  (define (type-error expr msg . irritants)
    (raise (condition (make-type-condition)
                      (make-who-condition "type checker")
                      (make-syntax-violation expr #f)
                      (make-message-condition msg)
                      (make-irritants-condition irritants)
                      (make-format-condition))))

  (define Void-id '#:Void)
  (define Void (make-data-type Void-id))
  (export Void)

  (define (write-type obj)
    (meta-cond [(zero? (optimize-level))
                  (unless (type? obj)
                    (assertion-violationf 'write-type
                      "expected (type? obj) but got ~s"
                      obj))])
    (cond [(meta-type? obj) (format #f "~s" (meta-type-id obj))]
          [(skolem-type? obj) todo]
          [(meta-row? obj) todo]
          [(skolem-row? obj) todo]
          [(type-row? obj) todo]
          [(Vector? obj) todo]
          [(Symbol? obj) todo]
          [(String? obj) "String"]
          [(Char? obj) "Char"]
          [(Bool? obj) "Bool"]
          [(FxVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(FxVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "FxVector")]
          [(FlVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(FlVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "FlVector")]
          [(ByteVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(ByteVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "ByteVector")]
          [(mu-type? obj) todo]
          [(data-type? obj)
            (let ([n (vector-length (data-type-covariants obj))]
                  [m (vector-length (data-type-contravariants obj))]
                  [id (if (symbol=? (data-type-id obj) Void-id) "()" (data-type-id obj))])
              (cond [(and (positive? n) (positive? m)) todo]
                    [(positive? n) `(,(format #f "~s" id) ,@(vector->list (vector-map write-type (data-type-covariants obj))))]
                    [(positive? m) todo]
                    [else id]))]
          [(function-type? obj) `(lambda ,(vector->list (vector-map write-type (function-type-parameter-types obj))) ,(write-type (function-type-return-type obj)))]
          [(universal-type? obj) todo]
          [(union-type? obj) todo]
          [(refined-type? obj) todo]
          [(literal-type? obj) obj]
          [(number-type? obj)
            (cond [(eq? obj Complex) "Complex"]
                  [(eq? obj Exact-Complex) "Exact-Complex"]
                  [(eq? obj Inexact-Complex) "Inexact-Complex"]
                  [(eq? obj Rational-Complex) "Rational-Complex"]
                  [(eq? obj Real) "Real"]
                  [(eq? obj Positive-Real) "Positive-Real"]
                  [(eq? obj Negative-Real) "Negative-Real"]
                  [(eq? obj Nonpositive-Real) "Nonpositive-Real"]
                  [(eq? obj Nonnegative-Real) "Nonnegative-Real"]
                  [(eq? obj Rational) "Rational"]
                  [(eq? obj Positive-Rational) "Positive-Rational"]
                  [(eq? obj Negative-Rational) "Negative-Rational"]
                  [(eq? obj Nonpositive-Rational) "Nonpositive-Rational"]
                  [(eq? obj Nonnegative-Rational) "Nonnegative-Rational"]
                  [(eq? obj Int) "Int"]
                  [(eq? obj Positive-Int) "Positive-Int"]
                  [(eq? obj Negative-Int) "Negative-Int"]
                  [(eq? obj Nonpositive-Int) "Nonpositive-Int"]
                  [(eq? obj Nonnegative-Int) "Nonnegative-Int"]
                  [(eq? obj Float) "Float"]
                  [(eq? obj Positive-Float) "Positive-Float"]
                  [(eq? obj Negative-Float) "Negative-Float"]
                  [(eq? obj Nonpositive-Float) "Nonpositive-Float"]
                  [(eq? obj Nonnegative-Float) "Nonnegative-Float"]
                  [else todo])]
          [else todo])))
