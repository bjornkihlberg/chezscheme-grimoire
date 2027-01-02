#!chezscheme

(import (chezscheme)
        (typed core)
        (dbg))

(define (type-check obj . objs)
  (eval  `(let ()
            (import-only  (chezscheme)
                          (typed))
            ,obj
            ,@objs)))

(assert (equal? (type-check '(: Real (: Int 5)))
                5))

(let ([expr (syntax->annotation #'(: Int (: Real 5)))])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-message e)
                                "~a is not a supertype of ~a in"))
              (assert (equal? (condition-irritants e)
                              '("Int" "Real")))])
    (type-check expr)
    (assert #f)))

(assert (equal? (type-check '(: Real ((lambda (x y) x) 1 3)))
                1))

(assert (equal? ((type-check '(: (lambda (Int) Int) (lambda (x) x))) 4)
                4))

(assert (equal? (type-check '(: Real ((lambda (f) (f 7)) (lambda (x) x))))
                7))

(let ([expr (syntax->annotation #'(: (lambda (Int) Int) (lambda (x y) x)))])
  (guard (e [(syntax-violation? e)
              (let ([stx-0 (syntax-violation-form e)]
                    [stx-1 (syntax-case expr () [(_ _ (_ x _)) #'x])])
                (assert (equal? (syntax->datum stx-0) '(x y)))
                (assert (eq? (syntax->annotation stx-0) (syntax->annotation stx-1))))
              (assert (string=? (condition-message e)
                                "expected one parameter but lambda literal has two in"))])
    (type-check expr)
    (assert #f)))

(assert (equal? (type-check '(: Real ((lambda (f) (f 7)) (lambda (x) (: Positive-Int x) x))))
                7))

(let ([expr (syntax->annotation #'(: Real ((lambda (f) (f 7)) (lambda (x) (: Negative-Int x) x))))])
  (guard (e [(type-condition? e)
              (let ([stx-0 (syntax-violation-form e)]
                    [stx-1 (syntax-case expr () [(_ _ ((_ _ (_ x)) _)) #'x])])
                (assert (equal? (syntax->datum stx-0) 7))
                (assert (eq? (syntax->annotation stx-0) (syntax->annotation stx-1))))
              (assert (string=? (condition-message e)
                                "~a is not inhabited by"))
              (assert (equal? (condition-irritants e)
                              '("Negative-Int")))])
    (type-check expr)
    (assert #f)))

(let ([expr (syntax->annotation #'(: Real (lambda (x) 4)))])
  (guard (e [(type-condition? e)
              (let ([stx-0 (syntax-violation-form e)]
                    [stx-1 (syntax-case expr () [(_ _ x) #'x])])
                (assert (equal? (syntax->datum stx-0) '(lambda (x) 4)))
                (assert (eq? (syntax->annotation stx-0) (syntax->annotation stx-1))))
              (assert (string=? (condition-message e)
                                "~a does not inhabit function"))
              (assert (equal? (condition-irritants e)
                              '("Real")))])
    (type-check expr)
    (assert #f)))
