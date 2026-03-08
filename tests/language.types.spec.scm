#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (prefix (unification) unification:)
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

(assert (eq? ((compile-type-expression #'()) '()) the-type-void))
(assert (unification:state? (core:type>= the-type-void the-type-void)))

(let ([type ((compile-type-expression #'5) '())])
  (assert (core:base-type? type))
  (assert (equal? (core:base-type-value type) 5))
  (assert (unification:state? (core:type>= type ((compile-type-expression #'5) '()))))
  (assert (not (core:type>= type ((compile-type-expression #'4) '())))))

(assert (unification:state? (core:type>= the-type-number the-type-number)))
(assert (not (core:type>= ((compile-type-expression #'4) '()) the-type-number)))
(assert (unification:state? (core:type>= the-type-number ((compile-type-expression #'4) '()))))

(assert (unification:state? (core:type>= the-type-number ((compile-type-expression #'4.0) '()))))
(assert (unification:state? (core:type>= the-type-number the-type-exact-number)))
(assert (not (core:type>= the-type-exact-number the-type-number)))
(assert (not (core:type>= the-type-exact-number ((compile-type-expression #'4.0) '()))))
(assert (unification:state? (core:type>= the-type-exact-number the-type-exact-number)))
(assert (unification:state? (core:type>= the-type-exact-number ((compile-type-expression #'4) '()))))

(let ([type ((compile-type-expression #'exact-number `([,#'exact-number . ,the-type-exact-number])) '())])
  (assert (unification:state? (core:type>= type the-type-exact-number)))
  (assert (unification:state? (core:type>= the-type-exact-number type))))

(let ([type ((compile-type-expression #'(=> (a) a) base-environment) '())])
  (assert (core:forall-type? type))
  (assert (core:nominal-type? ((core:forall-type-body/nominals-constructor type))))
  (assert (not (core:type>= ((core:forall-type-body/nominals-constructor type))
                            ((core:forall-type-body/nominals-constructor type)))))
  (assert (unification:var? ((core:forall-type-body/variables-constructor type))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/variables-constructor type)))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/variables-constructor type))
              ((core:forall-type-body/nominals-constructor type)))))
  (assert (unification:state?
            (core:type>=
              ((core:forall-type-body/nominals-constructor type))
              ((core:forall-type-body/variables-constructor type)))))
  (assert (unification:state? (core:type>= type type))))

(expect-syntax-error "unexpected type expression" ((pair number number) number number)
  ((compile-type-expression #'((pair number number) number number) base-environment) '()))

(expect-syntax-error "expected (pair type type) but got" (pair number)
  ((compile-type-expression #'(pair number) base-environment) '()))

(let ([t0 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t1 ((compile-type-expression #'(pair integer integer) base-environment) '())])
  (assert (core:super-type? t0))
  (assert (core:super-type? t1))
  (assert (unification:state? (core:type>= t0 t0)))
  (assert (unification:state? (core:type>= t1 t1)))
  (assert (unification:state? (core:type>= t0 t1)))
  (assert (not (core:type>= t1 t0))))

(let ([t0 ((compile-type-expression #'(=> (a) (pair a a)) base-environment) '())]
      [t1 ((compile-type-expression #'(pair number number) base-environment) '())]
      [t2 ((compile-type-expression #'(pair number integer) base-environment) '())]
      [t3 ((compile-type-expression #'(pair integer number) base-environment) '())])
  (assert (not (core:type>= t0 t1)))
  (assert (unification:state? (core:type>= t1 t0)))
  (assert (not (core:type>= t2 t0)))
  (assert (unification:state? (core:type>= t3 t0))))

(let ([t0 ((compile-type-expression #'(lambda (integer integer) integer) base-environment) '())]
      [t1 ((compile-type-expression #'(lambda (integer integer) number) base-environment) '())]
      [t2 ((compile-type-expression #'(lambda (number number) integer) base-environment) '())])
  (assert (unification:state? (core:type>= t0 t0)))
  (assert (unification:state? (core:type>= t1 t0)))
  (assert (not (core:type>= t0 t1)))
  (assert (unification:state? (core:type>= t1 t2)))
  (assert (not (core:type>= t2 t1))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer ..) integer) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer) integer) base-environment) '())
            ((compile-type-expression #'(lambda (integer integer ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (number integer) integer) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer number number integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer integer number number integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda () number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (number) number) base-environment) '())
            ((compile-type-expression #'(lambda () integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda () number) base-environment) '())
            ((compile-type-expression #'(lambda (number) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (number ..) number) base-environment) '())
            ((compile-type-expression #'(lambda (number) integer) base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression #'(lambda (integer ..) number) base-environment) '())
            ((compile-type-expression #'(lambda () integer) base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression #'(lambda (integer) number) base-environment) '())
            ((compile-type-expression #'(lambda (number ..) integer) base-environment) '()))))

(expect-syntax-error "expected (case-lambda clause clause clause ...) but got" (case-lambda integer)
  (compile-type-expression
    #'(case-lambda
        integer)
    base-environment))

(expect-syntax-error "expected case-lambda clause to be [(type ...) type] or [(type ... type ..) type] but got" integer
  ((compile-type-expression
    #'(case-lambda
        integer
        number)
    base-environment) '()))

(expect-syntax-error "redundant clause" [(integer) integer]
  ((compile-type-expression
    #'(case-lambda
        [(number) number]
        [(integer) integer])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(integer) integer]
  ((compile-type-expression
    #'(case-lambda
        [(integer ..) number]
        [(integer) integer])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(integer integer integer) integer]
  ((compile-type-expression
    #'(case-lambda
        [(integer ..) number]
        [(integer integer integer) integer])
    base-environment) '()))

(expect-syntax-error "redundant clause" [(integer ..) number]
  ((compile-type-expression
    #'(case-lambda
        [(integer) integer]
        [(integer ..) number]
        [(integer ..) number])
    base-environment) '()))

(expect-syntax-error "redundant clause" [() number]
  ((compile-type-expression
    #'(case-lambda
        [(integer) integer]
        [(integer ..) number]
        [() number])
    base-environment) '()))

(assert (core:case-procedure-type?
          ((compile-type-expression
                    #'(case-lambda
                        [(number) number]
                        [(integer ..) integer])
                    base-environment) '())))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(number) number]
                  [(integer ..) integer])
              base-environment) '())
            ((compile-type-expression
              #'(lambda (integer ..) integer)
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(integer) number]
                  [(integer ..) integer])
              base-environment) '())
            ((compile-type-expression
              #'(lambda (number ..) number)
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(integer) number]
                  [(integer ..) number])
              base-environment) '())
            ((compile-type-expression
              #'(lambda (number ..) integer)
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number) integer]
                  [(number ..) integer])
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer integer ..) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number) integer]
                  [(number ..) integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer integer ..) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number) integer]
                  [(number number) integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer integer ..) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [() integer]
                  [(number number) integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer integer ..) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [() integer])
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer integer integer) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [() integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [() integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number) integer]
                  [() integer])
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(lambda (integer) number)
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [(number ..) integer])
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(integer integer integer ..) number]
                  [(integer ..) number])
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [(number ..) integer])
              base-environment) '()))))

(assert (unification:state?
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(integer integer ..) number]
                  [(integer ..) number])
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [(number ..) integer])
              base-environment) '()))))

(assert (not
          (core:type>=
            ((compile-type-expression
              #'(case-lambda
                  [(integer integer integer ..) number]
                  [(integer ..) number])
              base-environment) '())
            ((compile-type-expression
              #'(case-lambda
                  [(number number number ..) integer]
                  [(number) integer])
              base-environment) '()))))
