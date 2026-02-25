#!chezscheme

(library (language typed)
  (export :
          define-typed-syntax
          let
          one-of
          lambda)

  (import (chezscheme)
          (language typed core)
          (prefix (unification) unification:)
          (dbg))

  (define-typed-syntax (: target-type code)
    (syntax-case code ()
      [(_ texpr expr)
        (let ([type (eval-type-expression #'texpr)])
          (cond [(type>= target-type type) =>
                  (lambda (state)
                    (parameterize ([local-type-state state])
                      (expand-typed-expression type #'expr)))]
                [else (syntax-error code (format "expected ~a but got ~a in" (type->string target-type) (type->string type)))]))]))

  (define-typed-syntax (let target-type code)
    (syntax-case code ()
      [(_ ([var* binding-expression*] ...) body* ... body)
        (let ([state (local-type-state)])
          (let loop ([vars #'(var* ...)])
            (unless (null? vars)
              (unless (identifier? (car vars)) (syntax-error (car vars) "expected identifier but got"))
              (for-each
                (lambda (var) (when (free-identifier=? (car vars) var) (syntax-error var "expected unique identifiers but got found duplicate")))
                (cdr vars))
              (loop (cdr vars))))
          (unless (null? #'(body* ...)) todo)
          (let ([binding-outputs_state_type-environment
                  (fold-left
                    (lambda (binding-outputs_state_type-environment var binding-expression)
                      (let ([var-type (unification:make-var (string-append "type-of-" (symbol->string (syntax->datum var))))]
                            [binding-outputs (vector-ref binding-outputs_state_type-environment 0)]
                            [state (vector-ref binding-outputs_state_type-environment 1)]
                            [type-environment (vector-ref binding-outputs_state_type-environment 2)])
                        (assert (unification:state? state))
                        (let-values ([(binding-output state)
                                        (parameterize ([local-type-state state])
                                          (expand-typed-expression var-type binding-expression))])
                          `#((,binding-output . ,binding-outputs) ,state ([,var . ,var-type] . ,type-environment)))))
                    `#(() ,state ,(type-environment))
                    #'(var* ...)
                    #'(binding-expression* ...))])
            (let-values ([(body-output state)
                            (parameterize ([local-type-state (vector-ref binding-outputs_state_type-environment 1)]
                                           [type-environment (vector-ref binding-outputs_state_type-environment 2)])
                              (expand-typed-expression target-type #'body))])
              (values (with-syntax ([(binding-output* ...) (vector-ref binding-outputs_state_type-environment 0)]
                                    [(var-output* ...) (reverse #'(var* ...))])
                        #`(let ([var-output* binding-output*] ...) #,body-output))
                      state))))]
      [(_ ...) (syntax-error code "expected (let ([id* expr*] ...) expr expr* ...) but got")]))

  (meta define one-of)

  (define-type-syntax (one-of code)
    (syntax-case code ()
      [(_ t0 t1 t* ...) (make-one-of-type (map eval-type-expression #'(t0 t1 t* ...)))]
      [(_ _) (syntax-error code "expected (one-of type0 type1 type* ...) but got")]))

  (define-type-syntax (lambda code)
    (syntax-case code ()
      [(_ (argument-type* ...) return-type)
        (make-procedure-type
          (map eval-type-expression #'(argument-type* ...))
          (eval-type-expression #'return-type))]
      [(_ _ ...) (syntax-error code "expected (lambda (type* ...) type) but got")]))

  (define-typed-syntax (lambda target-type code)
    (syntax-case code ()
      [(_ (arg* ...) body* ... body)
        (begin
          (unless (null? #'(body* ...)) todo)
          (unless (procedure-type? target-type) (syntax-error code (format "expected ~a but got procedure in" (type->string target-type))))
          (let ([n0 (length (procedure-type-argument-types target-type))]
                [n1 (length #'(arg* ...))])
            (unless (= n0 n1) (syntax-error (cadr (syntax->list code)) (format "expected ~r parameter~:p but got ~r parameter~:p in" n0 n1))))
          (let loop ([args #'(arg* ...)])
            (unless (null? args)
              (unless (identifier? (car args)) (syntax-error (car args) "expected identifier but got"))
              (cond [(memp (lambda (arg) (free-identifier=? (car args) arg)) (cdr args)) =>
                      (lambda (args) (syntax-error (car args) "expected unique identifiers but found duplicate"))]
                    [else (loop (cdr args))])))
          (let-values ([(body-output state)
                          (parameterize ([type-environment (fold-left (lambda (acc var var-type) `([,var . ,var-type] . ,acc)) (type-environment) #'(arg* ...) (procedure-type-argument-types target-type))])
                            (expand-typed-expression (procedure-type-return-type target-type) #'body))])
            (values #`(lambda (arg* ...) body* ... #,body-output) state)))]
      [(_ _ ...) (syntax-error code "expected (lambda (id* ...) expr expr* ...) but got")])))
