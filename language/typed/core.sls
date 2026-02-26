#!chezscheme

(library (language typed core)
  (export :
          define-typed-syntax
          define-type-syntax
          type-environment
          rho
          local-type-state
          eval-type-expression
          expand-typed-expression
          type>=
          type->string
          make-one-of-type
          make-procedure-type
          procedure-type?
          procedure-type-argument-types
          procedure-type-return-type)

  (import (chezscheme)
          (prefix (unification) unification:)
          (dbg))

  (meta define local-type-state
    (make-parameter
      (unification:make-state)
      (lambda (local-type-state)
        (if (unification:state? local-type-state)
            local-type-state
            (assertion-violationf
              'local-type-state
              "expected (unification:state? local-type-state) but got ~s"
              local-type-state)))))

  (meta module (type->string
                primitive-type?
                type?
                make-one-of-type
                one-of-type?
                one-of-type-items
                make-procedure-type
                procedure-type?
                procedure-type-argument-types
                procedure-type-return-type)
    (define (primitive-type? t)
      (or (null? t)
          (symbol? t)
          (number? t)
          (boolean? t)
          (string? t)
          (bytevector? t)
          (char? t)
          (fxvector? t)
          (flvector? t)))

    (define-record-type (one-of-type unsafe-make-one-of-type one-of-type?)
      [fields items])

    (define-record-type (procedure-type unsafe-make-procedure-type procedure-type?)
      [fields argument-types return-type])

    (define (type? t)
      (or (primitive-type? t)
          (one-of-type? t)
          (procedure-type? t)
          (unification:var? t)))

    (define (make-one-of-type items)
      (unless (list? items) (assertion-violationf 'make-one-of-type "expected (list? items) but got ~s" items))
      (unless (and (pair? items) (pair? (cdr items))) (assertion-violationf 'make-one-of-type "expected (and (pair? items) (pair? (cdr items))) but got ~s" items))
      (let loop ([acc '()] [items (fold-left (lambda (acc item) (if (one-of-type? item) (append (one-of-type-items item) acc) (cons item acc))) '() items)])
        (if (null? items)
            (unsafe-make-one-of-type acc)
            (begin
              (assert (not (one-of-type? (car items))))
              (unless (type? (car items)) (assertion-violationf 'make-one-of-type "expected (type? item) but got ~s" (car items)))
              (for-each (lambda (item) (when (equal? (car items) item) (warningf 'make-one-of-type "found duplicate alternative ~s" item))) (cdr items))
              (loop (cons (car items) acc) (cdr items))))))

    (define (make-procedure-type argument-types return-type)
      (unless (type? return-type) (assertion-violationf 'make-procedure-type "expected (type? return-type) but got ~s" return-type))
      (unless (list? argument-types) (assertion-violationf 'make-procedure-type "expected (list? argument-types) but got ~s" argument-types))
      (for-each (lambda (argument-type) (unless (type? argument-type) (assertion-violationf 'make-procedure-type "expected (type? argument-type) but got ~s" argument-type))) argument-types)
      (unsafe-make-procedure-type argument-types return-type))

    (define type->string
      (case-lambda
        [(t) (type->string t (local-type-state))]
        [(t state)
          (let type->string ([t t])
            (cond [(null? t) "'()"]
                  [(symbol? t) (format "'~s" t)]
                  [(primitive-type? t) (format "~s" t)]
                  [(one-of-type? t)
                    (call-with-string-output-port
                      (lambda (textual-output-port)
                        (put-string textual-output-port "(one-of")
                        (for-each (lambda (t)
                                    (put-char textual-output-port #\space)
                                    (put-string textual-output-port (type->string t)))
                                  (one-of-type-items t))
                        (put-char textual-output-port #\))))]
                  [(unification:var? t)
                    (let ([t (unification:walk t state)])
                      (if (unification:var? t)
                          (unification:var-name t)
                          (type->string t)))]
                  [(procedure-type? t)
                    (call-with-string-output-port
                      (lambda (textual-output-port)
                        (put-string textual-output-port "(lambda (")
                        (let ([arg-types (procedure-type-argument-types t)])
                          (when (pair? arg-types)
                            (put-string textual-output-port (type->string (car arg-types)))
                            (for-each (lambda (t)
                                        (put-char textual-output-port #\space)
                                        (put-string textual-output-port (type->string t)))
                                      (cdr arg-types))))
                        (put-string textual-output-port ") ")
                        (put-string textual-output-port (type->string (procedure-type-return-type t)))
                        (put-char textual-output-port #\))))]
                  [else (assertion-violationf 'type->string "not defined for type ~s" t)]))])))

  (meta define typed-expander)

  (meta define type-expander)

  (meta define type-environment
    (make-parameter '()
      (lambda (type-environment)
        (if (and (list? type-environment) (for-all (lambda (x/t) (and (pair? x/t) (identifier? (car x/t)) (type? (cdr x/t)))) type-environment))
            type-environment
            (assertion-violationf
              'type-environment
              "expected association list of id/type but got ~s"
              type-environment)))))

  (meta define (lookup-type-environment id)
    (unless (identifier? id) (assertion-violationf 'lookup-type-environment "expected (identifier? id) but got ~s" id))
    (cond [(assp (lambda (x) (free-identifier=? id x)) (type-environment)) => cdr]
          [else #f]))

  (meta define rho
    (make-parameter
      #f
      (lambda (rho)
        (if (or (not rho) (and (procedure? rho) (= (procedure-arity-mask rho) #b110)))
            rho
            (assertion-violationf
              'rho
              "expected #f or procedure with arity mask #b110 but got ~s"
              rho)))))

  (meta define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (local-type-state))]
      [(t0 t1 state)
        (let type>= ([t0 t0] [t1 t1] [state state])
          (cond [(and (one-of-type? t0) (one-of-type? t1))
                  (let loop ([t1s (one-of-type-items t1)] [state state])
                    (cond [(null? t1s) state]
                          [(type>= t0 (car t1s) state) =>
                            (lambda (state) (loop (cdr t1s) state))]
                          [else #f]))]
                [(one-of-type? t0)
                  (let loop ([t0s (one-of-type-items t0)])
                    (and (pair? t0s) (or (type>= (car t0s) t1 state) (loop (cdr t0s)))))]
                [(one-of-type? t1) #f]
                [(and (procedure-type? t0) (procedure-type? t1))
                  (and (= (length (procedure-type-argument-types t0))
                          (length (procedure-type-argument-types t1)))
                    (let loop  ([state (type>= (procedure-type-return-type t0) (procedure-type-return-type t1) state)]
                                [t0-args (procedure-type-argument-types t0)]
                                [t1-args (procedure-type-argument-types t1)])
                      (if (null? t0-args)
                          state
                          (and state
                            (loop (type>= (car t1-args) (car t0-args) state)
                                  (cdr t0-args)
                                  (cdr t1-args))))))]
                [else (unification:unify t0 t1 state)]))]))

  (meta define (eval-type-expression code)
    (define lookup (or (rho) (syntax-error code "rho missing for code")))
    (syntax-case code (quote)
      ['() '()]
      ['e (identifier? #'e) (datum e)]
      [(e e* ... . es)
        (cond [(and (identifier? #'e) (lookup #'e #'type-expander)) =>
                  (lambda (m) (m code))]
                [else todo])]
      [#(e* ...)            todo]
      [_
        (if (identifier? code)
            (lookup code)
            (let ([e (syntax->datum code)])
              (if (primitive-type? e) e (syntax-error code "unknown literal"))))]))

  (meta define (expand-typed-expression target-type code)
    (let ([lookup (or (rho) (syntax-error code "rho missing for code"))])
      (let-syntax  ([type->string (syntax-rules () [(_ t s) (type->string t s)])]
                    [type>= (syntax-rules () [(_ t0 t1 s) (type>= t0 t1 s)])])
        (let expand-typed-expression ([target-type target-type] [code code] [state (local-type-state)])
          (syntax-case code (quote)
            ['()
              (cond [(type>= target-type '() state) => (lambda (state) (values code state))]
                    [else (syntax-error code (format "expected ~a but got null literal" (type->string target-type state)))])]

            ['e (identifier? #'e)
              (cond [(type>= target-type (datum e) state) => (lambda (state) (values code state))]
                    [else (syntax-error code (format "expected ~a but got symbol literal" (type->string target-type state)))])]

            [(e e* ... . es)
              (cond [(and (identifier? #'e)
                          (or (lookup-type-environment #'e)
                              (lookup #'e #'type-environment))) =>
                      (lambda (t)
                        (unless (null? (datum es)) (syntax-error code "invalid application expression"))
                        (cond [(unification:var? t) todo]
                              [(procedure-type? t)
                                (let ([n0 (length (procedure-type-argument-types t))]
                                      [n1 (length #'(e* ...))])
                                  (unless (= n0 n1) (syntax-error #'e (format "procedure is defined for ~r argument~:p but were applied on ~r argument~:p in" n0 n1))))
                                (cond [(type>= target-type (procedure-type-return-type t) state) =>
                                        (lambda (state)
                                          (let loop ([arg-outputs '()] [arg-inputs #'(e* ...)] [arg-types (procedure-type-argument-types t)] [state state])
                                            (if (null? arg-inputs)
                                                (values #`(e #,@(reverse arg-outputs)) state)
                                                (let-values ([(arg-output state) (expand-typed-expression (car arg-types) (car arg-inputs) state)])
                                                  (loop (cons arg-output arg-outputs)
                                                        (cdr arg-inputs)
                                                        (cdr arg-types)
                                                        state)))))]
                                      [else (syntax-error code (format "expected ~a but got ~a in" (type->string target-type state) (type->string (procedure-type-return-type t) state)))])]
                              [else (syntax-error #'e (format "expected procedure but got ~a in variable" (type->string t state)))]))]

                    [(and (identifier? #'e) (lookup #'e #'typed-expander)) =>
                      (lambda (m) (parameterize ([local-type-state state]) (m target-type code)))]

                    [else (unless (null? (datum es)) (syntax-error code "invalid application expression"))
                          (let loop ([output-args '()] [arg-types '()] [i 0] [input-args #'(e* ...)] [state state])
                            (if (null? input-args)
                                (let-values ([(output-proc state) (expand-typed-expression (make-procedure-type (reverse arg-types) target-type) #'e state)])
                                  (values #`(#,output-proc #,@(reverse output-args)) state))
                                (let ([arg-type (unification:make-var (format "arg-~s" i))])
                                  (let-values ([(output-arg state) (expand-typed-expression arg-type (car input-args) state)])
                                    (loop (cons output-arg output-args)
                                          (cons arg-type arg-types)
                                          (add1 i)
                                          (cdr input-args)
                                          state)))))])]

            [#(e* ...) todo]

            [_
              (if (identifier? code)
                  (cond [(assp (lambda (var) (free-identifier=? code var)) (type-environment)) =>
                          (lambda (var/var-type)
                            (cond [(type>= target-type (cdr var/var-type) state) => (lambda (state) (values code state))]
                                  [else (syntax-error code
                                                      (format "expected ~a but got ~a in local variable"
                                                        (type->string target-type state)
                                                        (type->string (cdr var/var-type) state)))]))]
                        [(lookup code #'type-environment) =>
                          (lambda (var-type) todo)]
                        [else (syntax-error code "untyped identifier")])
                  (let ([e (syntax->datum code)])
                    (if (primitive-type? e)
                        (cond [(type>= target-type e state) => (lambda (state) (values code state))]
                              [else (syntax-error code (format "expected ~a but got" (type->string target-type state)))])
                        (syntax-error code "unknown literal"))))])))))

  (define-syntax (: code)
    (lambda (lookup)
      (parameterize ([rho lookup])
        (syntax-case code ()
          [(_ texpr expr)
            (let-values ([(output-code state)
                            (expand-typed-expression
                              (eval-type-expression #'texpr)
                              #'expr)])
              (assert (unification:state? state))
              output-code)]
          [(_ ...) (syntax-error code "expected (: type expr) but got")]))))

  (define-syntax (define-typed-syntax code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ (name type code) body body* ...)
          (let ()
            (unless (identifier? #'name) (syntax-error #'name "expected identifier but got"))
            (unless (identifier? #'code) (syntax-error #'code "expected identifier but got"))
            (unless (identifier? #'type) (syntax-error #'type "expected identifier but got"))
            (when (lookup #'name #'typed-expander) (syntax-error #'name "typed syntax already defined for"))
            #'(define-property name typed-expander (lambda (type code) body body* ...)))])))

  (define-syntax (define-type-syntax code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ (name code) body body* ...)
          (let ()
            (unless (identifier? #'name) (syntax-error #'name "expected identifier but got"))
            (unless (identifier? #'code) (syntax-error #'code "expected identifier but got"))
            (when (lookup #'name #'type-expander) (syntax-error #'name "type syntax already defined for"))
            #'(define-property name type-expander (lambda (code) body body* ...)))]))))
