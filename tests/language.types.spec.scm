#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (dbg))

(print-gensym 'pretty)

(define-syntax (expect-syntax-error code)
  (syntax-case code ()
    [(m msg form expr)
      #'(guard (e [(and (who-condition? e) (eq? (condition-who e) 'm)) (raise e)]
                  [(syntax-violation? e)
                    (unless (equal? (condition-message e) msg)
                      (syntax-error #'msg (format "~s =/=" (condition-message e))))
                    (let ([violation-form (syntax->datum (syntax-violation-form e))])
                      (unless (equal? violation-form 'form)
                        (syntax-error #'form (format "~s =/=" violation-form))))]
                  [else (raise e)])
          expr
          (syntax-violation 'm "expected syntax error in" #'expr))]))

(define-syntax (expect-type>= code)
  (syntax-case code ()
    [(m t0 t1)
      #'(unless (core:state?
                  ((core:type>=
                    ((compile-type-expression #'t0 base-environment) '())
                    ((compile-type-expression #'t1 base-environment) '())) (core:state)))
          (syntax-error #'m "test failed at"))]))

(define-syntax (expect-type=/= code)
  (syntax-case code ()
    [(m t0 t1)
      #'(unless (not
                  ((core:type>=
                    ((compile-type-expression #'t0 base-environment) '())
                    ((compile-type-expression #'t1 base-environment) '())) (core:state)))
          (syntax-error #'m "test failed at"))]))

(assert (eq? ((compile-type-expression #'()) '()) the-type-void))
(assert (core:state? ((core:type>= the-type-void the-type-void) (core:state))))

(let ([type ((compile-type-expression #'5) '())])
  (assert (core:base-type? type))
  (assert (equal? (core:base-type-value type) 5))
  (assert (core:state? ((core:type>= type ((compile-type-expression #'5) '())) (core:state))))
  (assert (not ((core:type>= type ((compile-type-expression #'4) '())) (core:state)))))

(assert (core:state? ((core:type>= the-type-number the-type-number) (core:state))))
(assert (not ((core:type>= ((compile-type-expression #'4) '()) the-type-number) (core:state))))
(assert (core:state? ((core:type>= the-type-number ((compile-type-expression #'4) '())) (core:state))))
(assert (core:state? ((core:type>= the-type-number ((compile-type-expression #'4.0) '())) (core:state))))
(assert (core:state? ((core:type>= ((compile-type-expression #'4) '()) ((compile-type-expression #'4) '())) (core:state))))

(let ([type ((compile-type-expression #'number `([,#'number . ,(core:base-type 777)])) '())])
  (assert (core:state? ((core:type>= type (core:base-type 777)) (core:state))))
  (assert (core:state? ((core:type>= (core:base-type 777) type) (core:state)))))

(let ([id '#:type])
  (let ([t0 (core:nominal-type id #f (vector (core:base-type 777)))]
        [t1 (core:nominal-type id #f (vector the-type-number))])
    (assert (core:state? ((core:type>= t0 t1) (core:state))))))

(let ([id '#:type])
  (let ([t0 (core:nominal-type id (vector the-type-number) #f)]
        [t1 (core:nominal-type id (vector (core:base-type 777)) #f)])
  (assert (core:state? ((core:type>= t0 t1) (core:state))))))

(assert (not ((core:type>= (core:nominal-type '#:type #f #f) (core:base-type 777)) (core:state))))

(let ([type ((compile-type-expression #'(forall (a) a) base-environment) '())])
  (assert (core:forall-type? type))
  (assert (core:nominal-type? ((core:forall-type-body/nominals-constructor type))))
  (assert (not ((core:type>= ((core:forall-type-body/nominals-constructor type))
                            ((core:forall-type-body/nominals-constructor type))) (core:state))))
  (assert (symbol? ((core:forall-type-body/variables-constructor type))))
  (assert (core:state?
            ((core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/variables-constructor type))) (core:state))))
  (assert (core:state?
            ((core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/nominals-constructor type))) (core:state))))
  (assert (core:state?
            ((core:type>=
              ((core:forall-type-body/nominals-constructor type))
              ((core:forall-type-body/variables-constructor type))) (core:state))))
  (assert (core:state? ((core:type>= type type) (core:state)))))

(expect-syntax-error "unexpected type expression" ((pair number number) number number)
  ((compile-type-expression #'((pair number number) number number) base-environment) '()))

(expect-syntax-error "expected (pair type type) but got" (pair number)
  ((compile-type-expression #'(pair number) base-environment) '()))

(let ([t0 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t1 ((compile-type-expression #'(pair 1337 1337) base-environment) '())])
  (assert (core:type? t0))
  (assert (core:type? t1))
  (assert (core:state? ((core:type>= t0 t0) (core:state))))
  (assert (core:state? ((core:type>= t1 t1) (core:state))))
  (assert (core:state? ((core:type>= t0 t1) (core:state))))
  (assert (not ((core:type>= t1 t0) (core:state)))))

(let ([t0 ((compile-type-expression #'(forall (a) (pair a a)) base-environment) '())]
      [t1 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t2 ((compile-type-expression #'(pair number 1337) base-environment) '())]
      [t3 ((compile-type-expression #'(pair 1337 number) base-environment) '())])
  (assert (not ((core:type>= t0 t1) (core:state))))
  (assert (core:state? ((core:type>= t1 t0) (core:state))))
  (assert (not ((core:type>= t2 t0) (core:state))))
  (assert (core:state? ((core:type>= t3 t0) (core:state)))))

(let ([t0 ((compile-type-expression #'(lambda (1337 1337) 1337) base-environment) '())]
      [t1 ((compile-type-expression #'(lambda (1337 1337) number) base-environment) '())]
      [t2 ((compile-type-expression #'(lambda (number number) 1337) base-environment) '())])
  (assert (core:state? ((core:type>= t0 t0) (core:state))))
  (assert (core:state? ((core:type>= t1 t0) (core:state))))
  (assert (not ((core:type>= t0 t1) (core:state))))
  (assert (core:state? ((core:type>= t1 t2) (core:state))))
  (assert (not ((core:type>= t2 t1) (core:state)))))

(expect-type>=
  (lambda (1337 1337 ..) 1337)
  (lambda (number number ..) 1337))

(expect-type>=
  (lambda (1337) 1337)
  (lambda (1337 1337 ..) 1337))

(expect-type>=
  (lambda (number 1337) 1337)
  (lambda (number number ..) 1337))

(expect-type>=
  (lambda (1337 1337 number number 1337) number)
  (lambda (number number ..) 1337))

(expect-type>=
  (lambda (1337 1337 number number 1337) number)
  (lambda (number ..) 1337))

(expect-type>=
  (lambda () number)
  (lambda (number ..) 1337))

(expect-type=/=
  (lambda (number) number)
  (lambda () 1337))

(expect-type=/=
  (lambda () number)
  (lambda (number) 1337))

(expect-type=/=
  (lambda (number ..) number)
  (lambda (number) 1337))

(expect-type=/=
  (lambda (1337 ..) number)
  (lambda () 1337))

(expect-type>=
  (lambda (1337) number)
  (lambda (number ..) 1337))

(assert (not ((core:type>=
                (core:nominal-type '#:type #f #f)
                ((compile-type-expression #'(lambda (1337) number) base-environment) '()))
              (core:state))))

(expect-syntax-error "expected (case-lambda clause clause clause ...) but got" (case-lambda 1337)
  (compile-type-expression
    #'(case-lambda
        1337)
    base-environment))

(expect-syntax-error "expected case-lambda clause to be [(type ...) type] or [(type ... type ..) type] but got" 1337
  ((compile-type-expression
    #'(case-lambda
        1337
        number)
    base-environment) '()))

(expect-syntax-error "redundant clause" [(1337) 1337]
  ((compile-type-expression
    #'(case-lambda
        [(number) number]
        [(1337) 1337])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(1337) 1337]
  ((compile-type-expression
    #'(case-lambda
        [(1337 ..) number]
        [(1337) 1337])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(1337 1337 1337) 1337]
  ((compile-type-expression
    #'(case-lambda
        [(1337 ..) number]
        [(1337 1337 1337) 1337])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(1337 ..) number]
  ((compile-type-expression
    #'(case-lambda
        [(1337) 1337]
        [(1337 ..) number]
        [(1337 ..) number])
    base-environment) '()))

(expect-syntax-error "redundant clause" [() number]
  ((compile-type-expression
    #'(case-lambda
        [(1337) 1337]
        [(1337 ..) number]
        [() number])
    base-environment) '()))

(assert (core:case-procedure-type?
          ((compile-type-expression
                    #'(case-lambda
                        [(number) number]
                        [(1337 ..) 1337])
                    base-environment) '())))

(expect-type=/=
  (case-lambda
    [(number) number]
    [(1337 ..) 1337])
  (lambda (1337 ..) 1337))

(expect-type=/=
  (case-lambda
    [(1337) number]
    [(1337 ..) 1337])
  (lambda (number ..) number))

(expect-type>=
  (case-lambda
    [(1337) number]
    [(1337 ..) number])
  (lambda (number ..) 1337))

(expect-type>=
  (lambda (1337) number)
  (case-lambda
    [(number) 1337]
    [(number ..) 1337]))

(expect-type>=
  (lambda (1337 1337 1337) number)
  (case-lambda
    [(number) 1337]
    [(number ..) 1337]))

(expect-type=/=
  (lambda (1337 1337 ..) number)
  (case-lambda
    [(number) 1337]
    [(number number) 1337]))

(expect-type=/=
  (lambda (1337 1337 ..) number)
  (case-lambda
    [() 1337]
    [(number number) 1337]))

(expect-type=/=
  (lambda (1337 1337 ..) number)
  (case-lambda
    [(number number number ..) 1337]
    [() 1337]))

(expect-type>=
  (lambda (1337 1337 1337) number)
  (case-lambda
    [(number number number ..) 1337]
    [() 1337]))

(expect-type=/=
  (lambda (1337) number)
  (case-lambda
    [(number number number ..) 1337]
    [() 1337]))

(expect-type=/=
  (lambda (1337) number)
  (case-lambda
    [(number number number) 1337]
    [() 1337]))

(expect-type>=
  (lambda (1337) number)
  (case-lambda
    [(number number number ..) 1337]
    [(number ..) 1337]))

(expect-type>=
  (case-lambda
    [(1337 1337 1337 ..) number]
    [(1337 ..) number])
  (case-lambda
    [(number number number ..) 1337]
    [(number ..) 1337]))

(expect-type>=
  (case-lambda
    [(1337 1337 ..) number]
    [(1337 ..) number])
  (case-lambda
    [(number number number ..) 1337]
    [(number ..) 1337]))

(expect-type=/=
  (case-lambda
    [(1337 1337 1337 ..) number]
    [(1337 ..) number])
  (case-lambda
    [(number number number ..) 1337]
    [(number) 1337]))

(expect-type>=
  (exists (a) a)
  number)

(expect-type=/=
  number
  (exists (a) a))

(expect-type>=
  (exists (a) a)
  (forall (a) a))

(expect-type=/=
  (forall (a) a)
  (exists (a) a))

(expect-type>=
  (exists (a) a)
  (exists (a) a))

(expect-type>=
  #(number 1337 number 1337 1337)
  (forall (a b) #(a b a b b)))

(expect-type=/=
  #(number 1337 number "hello" 1337)
  (forall (a b) #(a b a b b)))

(expect-type>=
  #(3 "dewey" 3 "dewey" "dewey")
  (forall (a b) #(a b a b b)))

(expect-type=/=
  #(3 "dewey" 3 "dewey" "dewey")
  number)
