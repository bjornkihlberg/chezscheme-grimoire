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
      [(_ _) (syntax-error code "expected (one-of t0 t1 t* ...) but got")]))

  (define-type-syntax (lambda code)
    (syntax-error code "not implemented type syntax"))

  (define-typed-syntax (lambda target-type code)
    (syntax-error code "not implemented typed syntax")))
