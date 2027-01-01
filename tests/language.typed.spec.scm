#!chezscheme

(import (chezscheme)
        (language typed)
        (language typed core)
        (only (static-analysis type-checker simple) meta-types-counter)
        (tests generator)
        (dbg))

(define (type-check obj . objs)
  (eval
    `(let ()
      (import-only (chezscheme) (language typed))
      ,obj
      ,@objs)))

(define gen:so
  (let*  ([gen:path (gen:string 5)]
          [gen:bfp (gen:fixnum 0 1000)]
          [gen:n (gen:fixnum 1 1000)])
    (lambda ()
      (let ([bfp (gen:bfp)])
        (make-source-object (source-file-descriptor (gen:path) 0) bfp (+ bfp (gen:n)))))))

(define ann
  (case-lambda
    [(so obj) (make-annotation obj so obj)]
    [(so obj stripped-obj) (make-annotation obj so stripped-obj)]))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 3.14)))
              (assert (equal? (condition-irritants e) '("Int")))]
            [else (raise e)])
    (type-check `(: Int ,(ann so 3.14)))
    (assert #f)))

(let ([x (force (gen:string 5))])
  (assert (equal? (type-check `(: String ,x)) x)))

(assert (equal? (type-check '(: Bool #t)) #t))
(assert (equal? (type-check '(: Bool #f)) #f))
(assert (equal? (type-check '(: Char #\t)) #\t))
(assert (equal? (type-check '(: #!eof #!eof)) #!eof))

(assert (equal? (type-check '(: '() '())) '()))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "unknown literal"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '())))]
            [else (raise e)])
    (type-check `(: Int ,(ann so '())))
    (assert #f)))

(assert (equal? (type-check '(: (Vector Int) #(1 2 3 4))) (vector 1 2 3 4)))

(assert (equal? (type-check '(: (Vector 4 Int) #(2 3 4 5))) (vector 2 3 4 5)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "expected ~r item~:p in vector literal but got ~r item~:p in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '#(3 4))))
              (assert (equal? (condition-irritants e) '(3 2)))]
            [else (raise e)])
    (type-check `(: (Vector 3 Int) ,(ann so '#(3 4))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) -1)))
              (assert (equal? (condition-irritants e) '("Positive-Int")))]
            [else (raise e)])
    (type-check `(: (Vector 3 Positive-Int) #(3 ,(ann so -1) 4)))
    (assert #f)))

(assert (equal? (type-check '(: #(Int Positive-Int Real 6) #(3 4 5 6))) (vector 3 4 5 6)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "expected ~r item~:p in vector literal but got ~r item~:p in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '#(4 5 6))))
              (assert (equal? (condition-irritants e) '(4 3)))]
            [else (raise e)])
    (type-check `(: #(Int Negative-Int Int Real) ,(ann so '#(4 5 6))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by vector"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '#(1 2 "yo"))))
              (assert (equal? (condition-irritants e) '("Real")))]
            [else (raise e)])
    (type-check `(: Real ,(ann so '#(1 2 "yo"))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 2)))
              (assert (equal? (condition-irritants e) '("String")))]
            [else (raise e)])
    (type-check `(: String ,(ann so 2)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) "lol")))
              (assert (equal? (condition-irritants e) '("Char")))]
            [else (raise e)])
    (type-check `(: Char ,(ann so "lol")))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) #\h)))
              (assert (equal? (condition-irritants e) '("Bool")))]
            [else (raise e)])
    (type-check `(: Bool ,(ann so #\h)))
    (assert #f)))

(assert (equal? (type-check '(: 'hello 'hello)) 'hello))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by symbol"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'x)))
              (assert (equal? (condition-irritants e) '("Bool")))]
            [else (raise e)])
    (type-check `(: Bool ',(ann so 'x)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by null literal"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '())))
              (assert (equal? (condition-irritants e) '("Complex")))]
            [else (raise e)])
    (type-check `(: Complex ',(ann so '())))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 99)))
              (assert (equal? (condition-irritants e) '(1337)))]
            [else (raise e)])
    (type-check `(: 1337 ',(ann so 99)))
    (assert #f)))

(assert (equal? (type-check '(: Int '5)) 5))

(assert (equal? (type-check '(: Char '#\t)) #\t))

(assert (equal? (type-check '(: FxVector #vfx(1 2 3))) #vfx(1 2 3)))
(assert (equal? (type-check '(: (FxVector 3) #vfx(1 2 3))) #vfx(1 2 3)))

(assert (equal? (type-check '(: FlVector #vfl(1.0 2.0 3.0))) #vfl(1.0 2.0 3.0)))
(assert (equal? (type-check '(: (FlVector 3) #vfl(1.0 2.0 3.0))) #vfl(1.0 2.0 3.0)))

(assert (equal? (type-check '(: ByteVector #vu8(1 2 3))) #vu8(1 2 3)))
(assert (equal? (type-check '(: (ByteVector 3) #vu8(1 2 3))) #vu8(1 2 3)))

(assert (equal? (type-check '(: FxVector '#vfx(1 2 3))) #vfx(1 2 3)))
(assert (equal? (type-check '(: (FxVector 3) '#vfx(1 2 3))) #vfx(1 2 3)))

(assert (equal? (type-check '(: FlVector '#vfl(1.0 2.0 3.0))) #vfl(1.0 2.0 3.0)))
(assert (equal? (type-check '(: (FlVector 3) '#vfl(1.0 2.0 3.0))) #vfl(1.0 2.0 3.0)))

(assert (equal? (type-check '(: ByteVector '#vu8(1 2 3))) #vu8(1 2 3)))
(assert (equal? (type-check '(: (ByteVector 3) '#vu8(1 2 3))) #vu8(1 2 3)))

(assert (equal? (type-check '(: #!eof '#!eof)) #!eof))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "expected application form for type constructor"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'Vector)))
              (assert (equal? (condition-irritants e) '()))]
            [else (raise e)])
    (type-check `(: ,(ann so 'Vector) (vector 1 2 3)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 5)))
              (assert (equal? (condition-irritants e) '("ByteVector")))]
            [else (raise e)])
    (type-check `(: ByteVector ,(ann so 5)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) #vu8())))
              (assert (equal? (condition-irritants e) '("(ByteVector 2)")))]
            [else (raise e)])
    (type-check `(: (ByteVector 2) ,(ann so (bytevector))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 5)))
              (assert (equal? (condition-irritants e) '("FxVector")))]
            [else (raise e)])
    (type-check `(: FxVector ,(ann so 5)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) #vfx())))
              (assert (equal? (condition-irritants e) '("(FxVector 2)")))]
            [else (raise e)])
    (type-check `(: (FxVector 2) ,(ann so (fxvector))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 5)))
              (assert (equal? (condition-irritants e) '("FlVector")))]
            [else (raise e)])
    (type-check `(: FlVector ,(ann so 5)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) #vfl())))
              (assert (equal? (condition-irritants e) '("(FlVector 2)")))]
            [else (raise e)])
    (type-check `(: (FlVector 2) ,(ann so (flvector))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "unknown type"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'list)))
              (assert (equal? (condition-irritants e) '()))]
            [else (raise e)])
    (type-check `(: (,(ann so 'list)) 55))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "unknown type"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 3)))
              (assert (equal? (condition-irritants e) '()))]
            [else (raise e)])
    (type-check `(: (,(ann so 3)) "lol"))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "expected (e ...) but got"))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (source-object? (annotation-source a)))
                (assert (equal? (annotation-stripped a) '(f 1 2 . 79))))
              (assert (equal? (syntax->datum (syntax-violation-subform e)) 79))]
            [else (raise e)])
    (type-check `(: ,(ann so '(f 1 2 . 79)) "lol"))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "unknown type"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'list)))
              (assert (equal? (condition-irritants e) '()))]
            [else (raise e)])
    (type-check `(: ,(ann so 'list) 55))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a type constructor and can't be applied in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(Bool))))
              (assert (equal? (condition-irritants e) '("Bool")))]
            [else (raise e)])
    (type-check `(: ,(ann so '(Bool)) 55))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "type constructor ~a has bitmask ~a but was applied on ~r argument~:p in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(Vector Int Int Int Int))))
              (assert (equal? (condition-irritants e) '("Vector" "#b110" 4)))]
            [else (raise e)])
    (type-check `(: ,(ann so '(Vector Int Int Int Int)) 55))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (eq? (condition-who e) 'quote))
              (assert (string=? (condition-message e) "expected null- or symbol-literal but got"))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(quote 1 2 3))))]
            [else (raise e)])
    (type-check `(: ,(ann so '(quote 1 2 3)) "lol"))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 5)))
              (assert (equal? (condition-irritants e) '("()")))]
            [else (raise e)])
    (type-check `(: () ,(ann so 5)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 5)))
              (assert (equal? (condition-irritants e) '(("#:Pair" "Int" "String"))))]
            [else (raise e)])
    (type-check
      '(define-data-type (Pair t0 t1))
      `(: (Pair Int String) ,(ann so 5)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'define-data-type))
              (assert (string=? (condition-message e) "invalid form"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(define-data-type Stuff))))]
            [else (raise e)])
    (type-check (ann so `(define-data-type Stuff)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'define-data-type))
              (assert (string=? (condition-message e) "invalid form"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(define-data-type (Stuff t t)))))]
            [else (raise e)])
    (type-check (ann so `(define-data-type (Stuff t t))))
    (assert #f)))

(assert (equal? (type-check `(: Int (: Int 42))) 42))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not inhabited by"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 42)))
              (assert (equal? (condition-irritants e) '("String")))]
            [else (raise e)])
    (type-check `(: String (: String ,(ann so 42))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(: Int 42))))
              (assert (equal? (condition-irritants e) '("String" "Int")))]
            [else (raise e)])
    (type-check `(: String ,(ann so '(: Int 42))))
    (assert #f)))

(assert (equal? (type-check (: Real (: Positive-Int 42))) 42))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(: Real 42))))
              (assert (equal? (condition-irritants e) '("Positive-Int" "Real")))]
            [else (raise e)])
    (type-check `(: Positive-Int ,(ann so '(: Real 42))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'define-typed-syntax))
              (assert (string=? (condition-message e) "invalid form"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(define-typed-syntax tjosan))))]
            [else (raise e)])
    (type-check
      (ann so '(define-typed-syntax tjosan)))
    (assert #f)))

(assert (equal? (type-check '(: (Vector Int) '#(1 x 3 4 5))) (vector 1 'x 3 4 5)))

(assert (equal? ((type-check '(: (lambda (Float String) Int) (lambda (x y) "hello" 314))) 4 5) 314))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'x)))
              (assert (equal? (condition-irritants e) '("Int" "Float")))]
            [else (raise e)])
    (type-check `(: (lambda (Float String) Int) (lambda (x y) ,(ann so 'x))))
    (assert #f)))

(assert (equal? ((type-check '(: (lambda (Float String) String) (lambda (x y) x y))) 4 5) 5))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'lambda))
              (assert (string=? (condition-message e) "expected two parameters but lambda literal has one in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(x))))]
            [else (raise e)])
    (type-check `(: (lambda (Float String) Int) (lambda ,(ann so '(x)) x)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'lambda))
              (assert (string=? (condition-message e) "expected (lambda (e* ...) e) but got"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(lambda Float Int))))]
            [else (raise e)])
    (type-check `(: ,(ann so '(lambda Float Int)) (lambda (x) x)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'obj)))
              (assert (equal? (condition-irritants e) '("Int" "String")))]
            [else (raise e)])
    (type-check
      '(define obj 55)
      '(define-property obj identifier-namespace (cons 'type String))
      `(: (lambda (Float String) Int) (lambda (x y) ,(ann so 'obj))))
    (assert #f)))

(assert (equal? ((type-check
                  '(define obj 55)
                  '(define-property obj identifier-namespace (cons 'type Int))
                  `(: (lambda (Float String) Int) (lambda (x y) obj))) 0 0)
                55))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "untyped identifier"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'obj)))]
            [else (raise e)])
    (type-check
      '(define obj 55)
      `(: (lambda (Float String) Int) (lambda (x y) ,(ann so 'obj))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (symbol=? (condition-who e) 'lambda))
              (assert (string=? (condition-message e) "not identifier syntax"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'lambda)))]
            [else (raise e)])
    (type-check `(: Int ,(ann so 'lambda)))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (string=? (condition-message e) "illegal application form"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(f 1 . 2))))]
            [else (raise e)])
    (type-check
      '(define f 55)
      `(: Int ,(ann so '(f 1 . 2))))
    (assert #f)))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 'x)))
              (assert (equal? (condition-irritants e) '("Positive-Int" "Real")))]
            [else (raise e)])
    (type-check
      '(define obj 55)
      '(define-property obj identifier-namespace (cons 'type Real))
      `(: Positive-Int ((lambda (x) ,(ann so 'x)) obj)))
    (assert #f)))

(assert (equal? (type-check
                  '(define obj 55)
                  '(define-property obj identifier-namespace (cons 'type Positive-Int))
                  `(: Real ((lambda (x) x) obj)))
                55))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a does not inhabit function"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '(lambda (x) x))))
              (assert (equal? (condition-irritants e) '("Positive-Int")))]
            [else (raise e)])
    (type-check `(: Positive-Int ,(ann so '(lambda (x) x))))
    (assert #f)))

(assert (equal? (type-check `(: Real ((lambda (f) (f 5 "hello")) (lambda (x y) x))))
                5))

(assert (equal? (type-check `(: Real ((: (lambda ((lambda (Int String) Int)) Int) (lambda (f) (f 5 "hello"))) (lambda (x y) x))))
                5))

(parameterize ([meta-types-counter 0])
  (let ([so (force gen:so)])
    (guard (e [(type-condition? e)
                (assert (string=? (condition-who e) "type checker"))
                (assert (string=? (condition-message e) "~a is not a supertype of ~a in"))
                (assert (not (syntax-violation-subform e)))
                (let ([a (syntax->annotation (syntax-violation-form e))])
                  (assert (equal? (annotation-source a) so))
                  (assert (equal? (annotation-stripped a) '(: (lambda ((lambda (Int String) Int)) Int) (lambda (f) (f 5 "hello"))))))
                (assert (equal? (condition-irritants e)
                                '((lambda ((lambda ("#:mt-2" "#:mt-3") "#:mt-3")) "Real")
                                  (lambda ((lambda ("Int" "String") "Int")) "Int"))))]
              [else (raise e)])
      (type-check `(: Real (,(ann so '(: (lambda ((lambda (Int String) Int)) Int) (lambda (f) (f 5 "hello")))) (lambda (x y) y))))
      (assert #f))))
