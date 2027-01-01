#!chezscheme

(import (chezscheme)
        (typed core)
        (static-analysis type-checker simple)
        (dbg))

(print-gensym 'pretty)

(parameterize ([local-variable-scope '()])
  (assert (not (lookup-local #'#:x))))

(let ([x #'#:x]
      [t0 (make-skolem-type)]
      [t1 (make-skolem-type)])
  (parameterize ([local-variable-scope `([,x . ,t0] [,x . ,t1])])
    (assert (not (lookup-local #'#:x)))
    (assert (eq? (lookup-local x) t0))))

(let ([e #'#:e])
  (guard (e [else (assert (type-condition? e))
                  (assert (syntax-violation? e))
                  (assert (who-condition? e))
                  (assert (message-condition? e))
                  (assert (irritants-condition? e))
                  (assert (format-condition? e))])
    (raise (type-error e "hey ~a lets ~a ~s" "ho" "go"))
    (assert #f)))

(assert (not ((lookup) #'#:x)))
(assert (not ((lookup) #'#:x #'#:key)))

(guard (e [else (assert (assertion-violation? e))
                (assert (eq? (condition-who e) 'write-type))
                (assert (string=? (condition-message e)
                                  "expected (or (type? obj) (row? obj)) but got ~s"))
                (assert (equal? (condition-irritants e)
                                (list even?)))])
  (write-type even?))

(parameterize ([meta-types-counter 0])
  (assert (equal? (write-type (make-meta-type))
                  "#:mt-0"))
  (assert (equal? (write-type (make-skolem-type))
                  "#:st-1"))
  (assert (equal? (write-type (make-meta-row))
                  "#:mr-2"))
  (assert (equal? (write-type (make-skolem-row))
                  "#:sr-3")))

(assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"] [z . #f]) #f))
                "({x: 5} {y: \"hello\"} {z: #f})"))

(parameterize ([meta-types-counter 0])
  (assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"]) (make-meta-row)))
                  "({x: 5} {y: \"hello\"} | #:mr-0)"))
  (assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"]) (make-skolem-row)))
                  "({x: 5} {y: \"hello\"} | #:sr-1)")))

(assert (equal? (write-type (Vector Real)) "(Vector Real)"))
(assert (equal? (write-type (Vector 5 Real)) "(Vector 5 Real)"))

(assert (equal? (write-type Symbol) "Symbol"))
(assert (equal? (write-type String) "String"))
(assert (equal? (write-type Char) "Char"))
(assert (equal? (write-type Bool) "Bool"))

(assert (equal? (write-type (FxVector)) "FxVector"))
(assert (equal? (write-type (FxVector 5)) "(FxVector 5)"))

(assert (equal? (write-type (FlVector)) "FlVector"))
(assert (equal? (write-type (FlVector 5)) "(FlVector 5)"))

(assert (equal? (write-type (ByteVector)) "ByteVector"))
(assert (equal? (write-type (ByteVector 5)) "(ByteVector 5)"))

(assert (equal? (write-type (make-data-type '#:MyType (vector) (vector))) "#:MyType"))

(assert (equal? (write-type (make-data-type '#:MyType (vector) (vector String)))
                "(#:MyType String)"))
(assert (equal? (write-type (make-data-type '#:MyType (vector String) (vector)))
                "(#:MyType String)"))
(assert (equal? (write-type (make-data-type '#:MyType (vector String) (vector Bool)))
                "(#:MyType String Bool)"))

(assert (equal? (write-type (make-mu-type (make-data-type '#:MyType (vector) (vector String)) (lambda () String)))
                "(#:MyType String)"))
(assert (equal? (write-type (make-mu-type (make-data-type '#:MyType (vector String) (vector)) (lambda () String)))
                "(#:MyType String)"))
(assert (equal? (write-type (make-mu-type (make-data-type '#:MyType (vector String) (vector Bool)) (lambda () String)))
                "(#:MyType String Bool)"))

(assert (equal? (write-type (make-function-type (vector Real String) Char))
                "(ꟛ Real String Char)"))
(assert (equal? (write-type (make-function-type (vector Real String) Void))
                "(ꟛ Real String ())"))

(let ([t (make-universal-type '(type type row) (lambda (t u r) (make-data-type '#:MyType (vector u t r))))])
  (parameterize ([meta-types-counter 0])
    (assert (equal? (write-type t) "(∀ #:mt-0 #:mt-1 #:mr-2 => (#:MyType #:mt-1 #:mt-0 #:mr-2))"))))

(assert (equal? (write-type (make-union-type)) "(U)"))
(assert (equal? (write-type (make-union-type Real String String Void))
                "(U Real String String ())"))

(assert (equal? (write-type (make-refined-type (make-data-type '#:MyType) '[cool . #t] '[nice . 69]))
                "(? #:MyType [cool #t] [nice 69])"))

(assert (equal? (write-type Exact-Complex) "Exact-Complex"))
(assert (equal? (write-type Inexact-Complex) "Inexact-Complex"))
(assert (equal? (write-type Rational-Complex) "Rational-Complex"))
(assert (equal? (write-type Real) "Real"))
(assert (equal? (write-type Positive-Real) "Positive-Real"))
(assert (equal? (write-type Negative-Real) "Negative-Real"))
(assert (equal? (write-type Nonpositive-Real) "Nonpositive-Real"))
(assert (equal? (write-type Nonnegative-Real) "Nonnegative-Real"))
(assert (equal? (write-type Rational) "Rational"))
(assert (equal? (write-type Positive-Rational) "Positive-Rational"))
(assert (equal? (write-type Negative-Rational) "Negative-Rational"))
(assert (equal? (write-type Nonpositive-Rational) "Nonpositive-Rational"))
(assert (equal? (write-type Nonnegative-Rational) "Nonnegative-Rational"))
(assert (equal? (write-type Int) "Int"))
(assert (equal? (write-type Positive-Int) "Positive-Int"))
(assert (equal? (write-type Negative-Int) "Negative-Int"))
(assert (equal? (write-type Nonpositive-Int) "Nonpositive-Int"))
(assert (equal? (write-type Nonnegative-Int) "Nonnegative-Int"))
(assert (equal? (write-type Float) "Float"))
(assert (equal? (write-type Positive-Float) "Positive-Float"))
(assert (equal? (write-type Negative-Float) "Negative-Float"))
(assert (equal? (write-type Nonpositive-Float) "Nonpositive-Float"))
(assert (equal? (write-type Nonnegative-Float) "Nonnegative-Float"))
(assert (equal? (write-type Complex) "Complex"))

(assert (equal? (write-type 1) "1"))
(assert (equal? (write-type "hello") "\"hello\""))
(assert (equal? (write-type #t) "#t"))

(assert (eq? (eval-type '()) Void))

(let ([expr (syntax->annotation #'(lambda))])
  (guard (e [(syntax-violation? e)
              (assert (eq? (condition-who e) 'lambda))
              (assert (equal? (condition-message e)
                              "expected (lambda (e* ...) e) but got"))
              (assert (eq? (syntax-violation-form e) expr))
              (assert (not (syntax-violation-subform e)))])
    (eval-type expr)
    (assert #f)))

(define rho
  (case-lambda
    [(id) (assert #f)]
    [(id key)
      (assert (free-identifier=? key #'type-namespace))
      (cond [(free-identifier=? id #'Real) Real]
            [(free-identifier=? id #'Int) Int]
            [(free-identifier=? id #'Float) Float]
            [(free-identifier=? id #'String) String]
            [(free-identifier=? id #'FxVector) FxVector]
            [(free-identifier=? id #'Vector) Vector]
            [else #f])]))

(parameterize ([lookup rho])
  (assert (equal? (eval-type #'(lambda (Real Int) Float))
                  (make-function-type (vector Real Int) Float))))

(assert (equal? (eval-type #''sym) 'sym))
(assert (equal? (eval-type #''()) '()))

(let ([expr #''(a b c)])
  (guard (e [(syntax-violation? e)
              (assert (eq? (condition-who e) 'quote))
              (assert (string=? (condition-message e)
                                "expected null- or symbol-literal but got"))
              (assert (eq? (syntax-violation-form e) expr))
              (assert (not (syntax-violation-subform e)))])
    (eval-type expr)
    (assert #f)))

(parameterize ([lookup rho])
  (assert (equal? (eval-type #'#(Real Real String))
                  (vector Real Real String))))

(let ([expr #'(() Real String)])
  (guard (e [(syntax-violation? e)
              (assert (eq? (condition-who e) 'eval-type))
              (assert (string=? (condition-message e)
                                "expected identifier but got"))
              (assert (eq? (syntax-violation-form e) expr))
              (let ([stx-0 (syntax-violation-subform e)]
                    [stx-1 (car (syntax->list expr))])
                (assert (eq? (syntax->datum stx-0) '()))
                (assert (eq? (syntax->datum stx-1) '()))
                (assert (eq? (syntax->annotation stx-0) (syntax->annotation stx-1))))])
    (eval-type expr)
    (assert #f)))

(let ([expr #'(f Real String . 55)])
  (guard (e [(syntax-violation? e)
              (assert (eq? (condition-who e) 'eval-type))
              (assert (string=? (condition-message e)
                                "expected (e ...) but got"))
              (assert (eq? (syntax-violation-form e) expr))
              (assert (eq? (syntax->datum (syntax-violation-subform e)) 55))])
    (eval-type expr)
    (assert #f)))

(parameterize ([lookup rho])
  (assert (equal? (eval-type #'(FxVector 5))
                  (FxVector 5)))
  (assert (equal? (eval-type #'(Vector 5 Real))
                  (Vector 5 Real)))
  (guard (e [(type-condition? e)
              (assert (string=? (condition-message e)
                                "~a is not a type constructor and can't be applied in"))
              (assert (equal? (condition-irritants e)
                              '("String")))])
    (eval-type #'(String 5))
    (assert #f))
  (guard (e [(type-condition? e)
              (assert (string=? (condition-message e)
                                "type constructor ~a has bitmask ~a but was applied on ~r argument~:p in"))
              (assert (equal? (condition-irritants e)
                              '("Vector" "#b110" 3)))])
    (eval-type #'(Vector Real Real Real))
    (assert #f))
  (guard (e [(type-condition? e)
              (assert (string=? (condition-message e)
                                "unknown type"))
              (assert (equal? (condition-irritants e)
                              '()))])
    (eval-type #'(MyType Real Real Real))
    (assert #f)))
