#!chezscheme

(import (chezscheme)
        (dbg))

(print-gensym 'pretty)

(define typed-language-environment
  (environment
    '(chezscheme)
    '(language typed)
    '(prefix (unification) unification:)))

(define (expand-typed-language expression)
  (expand expression typed-language-environment))

(assert (equal? (expand-typed-language '(: 2 2))
                2))

(define-syntax expect-type-error
  (syntax-rules ()
    [(_ msg irritant expression)
      (guard (e [(and (syntax-violation? e) (message-condition? e))
                  (assert (not (syntax-violation-subform e)))
                  (unless (equal? (condition-message e) msg)
                    (syntax-error #'msg (format "got ~s but expected" (condition-message e))))
                  (let ([datum (syntax->datum (syntax-violation-form e))])
                    (unless (equal? datum irritant)
                      (syntax-error #'irritant (format "got ~s but expected" datum))))]
                [else (raise e)])
        (expand-typed-language 'expression)
        (assert #f))]))

(expect-type-error "expected 3 but got" 2
  (: 3 2))

(expect-type-error "expected '() but got" 2
  (: '() 2))

(expect-type-error "expected 3 but got null literal" ''()
  (: 3 '()))

(expect-type-error "expected 'x but got" 2
  (: 'x 2))

(expect-type-error "expected 3 but got symbol literal" ''x
  (: 3 'x))

(assert (equal? (expand-typed-language
                  '(let ()
                    (define-syntax x (make-compile-time-value 1337))
                    (: x 1337)))
                1337))

(assert (equal? (expand-typed-language
                  '(let ()
                    (define-syntax x (make-compile-time-value (unification:make-var)))
                    (: x 1337)
                    (: x 42)))
                '(begin 1337 42)))

(assert (equal? (expand-typed-language
                  '(: 55 (let () 55)))
                '55))

(expect-type-error "expected 11 but got" 20
  (: 11 (let () 20)))

(expect-type-error "untyped identifier" 'y
  (let ([y 11]) (: 11 (let () y))))

(syntax-case (expand-typed-language '(: 55 (let ([x 55]) x))) (let)
  [(let ([x 55]) y)
    (begin
      (assert (symbol? #'x))
      (assert (symbol? #'y))
      (assert (eq? #'x #'y)))]
  [_ (assert #f)])

(syntax-case (expand-typed-language '(: 55 (let ([x 55] [y 30]) x))) (let)
  [(let ([y 30] [x 55]) z)
    (begin
      (assert (symbol? #'x))
      (assert (symbol? #'y))
      (assert (symbol? #'z))
      (assert (eq? #'x #'z))
      (assert (not (eq? #'x #'y))))]
  [_ (assert #f)])

(expect-type-error "expected 55 but got 33 in local variable" 'x
  (: 55 (let ([x 33]) x)))

(expect-type-error "expected 55 but got 70 in" '(: 70 x)
  (: 55 (let ([x 55]) (: 70 x))))

(expect-type-error "expected 55 but got 99 in local variable" 'x
  (: 55 (let ([x 99]) (: 55 x))))

(syntax-case (expand-typed-language '(: 55 (let ([x 55]) (let ([y x]) (: 55 y))))) (let)
  [(let ([x0 55]) (let ([y0 x1]) y1))
    (begin
      (assert (symbol? #'x0))
      (assert (symbol? #'x1))
      (assert (symbol? #'y0))
      (assert (symbol? #'y1))
      (assert (eq? #'x0 #'x1))
      (assert (eq? #'y0 #'y1)))]
  [_ (assert #f)])

(assert (equal? (expand-typed-language '(: (one-of 2 3) 3)) 3))

(assert (equal? (expand-typed-language '(: (one-of (one-of 2 4) 3) 4)) 4))

(expect-type-error "expected (one-of 8 9 1) but got" 5
  (: (one-of 8 9 1) 5))

(assert (equal? (expand-typed-language '(: (one-of 2 3 7 9) (: (one-of 3 2) 3))) 3))

(expect-type-error "expected (one-of 8 9 1) but got (one-of 8 1 5 9) in" '(: (one-of 8 1 5 9) 5)
  (: (one-of 8 9 1) (: (one-of 8 1 5 9) 5)))

(expect-type-error "expected 5 but got (one-of 8 1 5 9) in" '(: (one-of 8 1 5 9) 5)
  (: 5 (: (one-of 8 1 5 9) 5)))

(expect-type-error "expected 5 but got procedure in" '(lambda () 4)
  (: 5 (lambda () 4)))

(expect-type-error "expected one parameter but got zero parameters in" '()
  (: (lambda (4) 5) (lambda () 4)))

(expect-type-error "expected one parameter but got two parameters in" '(x y)
  (: (lambda (4) 5) (lambda (x y) 4)))

(expect-type-error "expected identifier but got" 4
  (: (lambda (4) 5) (lambda (4) 4)))

(expect-type-error "expected unique identifiers but found duplicate" 'x
  (: (lambda (4 5 6) 5) (lambda (x y x) 4)))

(expect-type-error "expected 5 but got 4 in local variable" 'x
  (: (lambda (4) 5) (lambda (x) x)))

(expect-type-error "expected 5 but got" 4
  (: (lambda (4) 5) (lambda (x) 4)))

(syntax-case (expand-typed-language '(: (lambda (4) 4) (lambda (x) x))) (lambda)
  [(lambda (x0) x1)
    (begin
      (assert (symbol? #'x0))
      (assert (symbol? #'x1))
      (assert (eq? #'x0 #'x1)))]
  [_ (assert #f)])

(syntax-case (expand-typed-language '(: (lambda (4) 4) (lambda (x) 4))) (lambda)
  [(lambda (x) 4) (assert (symbol? #'x))]
  [_ (assert #f)])

(expect-type-error "procedure is defined for one argument but were applied on three arguments in" 'f
  (: (lambda ((lambda (4) 5)) 6) (lambda (f) (f 4 5 6))))

(expect-type-error "expected three parameters but got two parameters in" '(x y)
  (: 5 ((lambda (x y) y) 4 5 6)))

(expect-type-error "expected 6 but got (one-of 5 6) in" '(f 4)
  (: (lambda ((lambda ((one-of 4 7)) (one-of 5 6))) 6) (lambda (f) (f 4))))

(expect-type-error "expected (lambda (4) 6) but got (lambda (4) 5) in local variable" 'f
  (: (lambda ((lambda (4) 5)) (lambda (4) 6)) (lambda (f) f)))

(expect-type-error "expected 6 but got 5 in" '(f 3)
  (: (lambda ((lambda (4) 5)) 6) (lambda (f) (f 3))))

(expect-type-error "expected (lambda (3) 6) but got" 4
  (: 6 (4 3)))

(syntax-case (expand-typed-language '(: (lambda ((lambda ((one-of 7 4)) 5)) (one-of 7 9 5 8)) (lambda (f) (f 4)))) (lambda)
  [(lambda (f0) (f1 4))
    (begin
      (assert (symbol? #'f0))
      (assert (symbol? #'f1))
      (assert (eq? #'f0 #'f1)))]
  [_ (assert #f)])

(expect-type-error "expected 7 but got" 4
  (: 7 ((lambda (x) 4) 6)))

(expect-type-error "expected 7 but got 6 in local variable" 'x
  (: 7 ((lambda (x) x) 6)))

(syntax-case (expand-typed-language '(: (one-of 7 9) ((lambda (x y) x) 9 5))) (let)
  [(let ([x0 9] [y 5]) x1)
    (begin
      (assert (symbol? #'x0))
      (assert (symbol? #'x1))
      (assert (symbol? #'y))
      (assert (eq? #'x0 #'x1)))]
  [_ (assert #f)])

(expect-type-error "expected procedure but got 1 in variable" 'x
  (: (lambda (1) 2) (lambda (x) (x 7))))
