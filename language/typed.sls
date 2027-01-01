#!chezscheme

(library (language typed)
  (export identifier-namespace
          define-data-type
          define-typed-syntax
          quote
          lambda
          :)

  (import (chezscheme)
          (language typed core)
          (static-analysis type-checker simple)
          (only (utilities) ~~> ~>)
          (dbg))

  (meta define identifier-namespace)
  (meta define type-namespace)

  (meta define lookup (make-parameter #f))

  (define-property Complex type-namespace Complex)
  (define-property Exact-Complex type-namespace Exact-Complex)
  (define-property Inexact-Complex type-namespace Inexact-Complex)
  (define-property Rational-Complex type-namespace Rational-Complex)
  (define-property Real type-namespace Real)
  (define-property Positive-Real type-namespace Positive-Real)
  (define-property Negative-Real type-namespace Negative-Real)
  (define-property Nonpositive-Real type-namespace Nonpositive-Real)
  (define-property Nonnegative-Real type-namespace Nonnegative-Real)
  (define-property Rational type-namespace Rational)
  (define-property Positive-Rational type-namespace Positive-Rational)
  (define-property Negative-Rational type-namespace Negative-Rational)
  (define-property Nonpositive-Rational type-namespace Nonpositive-Rational)
  (define-property Nonnegative-Rational type-namespace Nonnegative-Rational)
  (define-property Int type-namespace Int)
  (define-property Positive-Int type-namespace Positive-Int)
  (define-property Negative-Int type-namespace Negative-Int)
  (define-property Nonpositive-Int type-namespace Nonpositive-Int)
  (define-property Nonnegative-Int type-namespace Nonnegative-Int)
  (define-property Float type-namespace Float)
  (define-property Positive-Float type-namespace Positive-Float)
  (define-property Negative-Float type-namespace Negative-Float)
  (define-property Nonpositive-Float type-namespace Nonpositive-Float)
  (define-property Nonnegative-Float type-namespace Nonnegative-Float)

  (export Complex)
  (export Exact-Complex)
  (export Inexact-Complex)
  (export Rational-Complex)
  (export Real)
  (export Positive-Real)
  (export Negative-Real)
  (export Nonpositive-Real)
  (export Nonnegative-Real)
  (export Rational)
  (export Positive-Rational)
  (export Negative-Rational)
  (export Nonpositive-Rational)
  (export Nonnegative-Rational)
  (export Int)
  (export Positive-Int)
  (export Negative-Int)
  (export Nonpositive-Int)
  (export Nonnegative-Int)
  (export Float)
  (export Positive-Float)
  (export Negative-Float)
  (export Nonpositive-Float)
  (export Nonnegative-Float)

  (define-property Symbol type-namespace Symbol)
  (define-property String type-namespace String)
  (define-property Char type-namespace Char)
  (define-property Bool type-namespace Bool)

  (export Symbol)
  (export String)
  (export Char)
  (export Bool)

  (define-property Vector type-namespace Vector)
  (define-property FxVector type-namespace FxVector)
  (define-property FlVector type-namespace FlVector)
  (define-property ByteVector type-namespace ByteVector)

  (export Vector)
  (export FxVector)
  (export FlVector)
  (export ByteVector)

  (define-property Void type-namespace Void)

  (export Void)

  (meta define (unique-identifiers? ids)
    (and (for-all identifier? ids)
      (let loop ([ids ids])
        (or (null? ids)
            (and (not (exists (~~> (free-identifier=? <> (car ids))) (cdr ids)))
              (loop (cdr ids)))))))

  (define-syntax (define-typed-syntax code)
    (syntax-case code ()
      [(_ (name state type stx) body body* ...)
        (and (identifier? #'name)
          (identifier? #'state)
          (identifier? #'type)
          (identifier? #'stx))
        #'(define-property name identifier-namespace
            (cons 'expander
                  (lambda (state type stx)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (state? state))
                                  (assert (type? type))])
              body body* ...)))]
      [_ (syntax-violation 'define-typed-syntax "invalid form" code)]))

  (define-syntax (define-data-type code)
    (syntax-case code ()
      [(_ (name arg* ...)) (and (identifier? #'name) (unique-identifiers? #'(arg* ...)))
        (begin
          (with-syntax ([name-id (datum->syntax #'name (gensym (symbol->string (datum name))))])
            #'(begin
                (meta define (name arg* ...) (make-data-type 'name-id (vector arg* ...)))
                (define-property name type-namespace name))))]
      [_ (syntax-violation 'define-data-type "invalid form" code)]))

  (meta define (eval-type texpr)
    (let* ([lookup (lookup)] [lookup (lambda (id) (lookup id #'type-namespace))])
      (let eval-type ([texpr texpr])
        (syntax-case texpr (quote lambda)
          [() Void]
          [(lambda _ ... . _)
            (syntax-case texpr ()
              [(_ (arg* ...) ret)
                (let ([args (vector-map eval-type (list->vector #'(arg* ...)))]
                      [rets (eval-type #'ret)])
                  (meta-cond [(fx= (debug-level) 3)
                                (vector-for-each (~~> (assert (type? <>))) args)
                                (assert (type? rets))])
                  (make-function-type args rets))]
              [(m _ ... . _) (syntax-violation (datum m) (format #f "expected (~s (e* ...) e) but got" (datum m)) texpr)])]
          [(quote _ ... . _)
            (syntax-case texpr ()
              [(_ ()) '()]
              [(_ e) (identifier? #'e) (datum e)]
              [(m _ ... . _) (syntax-violation (datum m) "expected null- or symbol-literal but got" texpr)])]
          [(e e* ... . ())
            (cond [(and (identifier? #'e) (lookup #'e)) => (lambda (type-constructor)
                    (unless (procedure? type-constructor)
                      (type-error texpr
                        "~a is not a type constructor and can't be applied in"
                        (write-type type-constructor)))
                    (let ([es #'(e* ...)])
                      (unless (logbit? (length es) (procedure-arity-mask type-constructor))
                        (type-error texpr
                          "type constructor ~a has bitmask ~a but was applied on ~r argument~:p in"
                          (format #f "~s" (datum e))
                          (parameterize ([print-radix 2])
                            (format #f "~s" (procedure-arity-mask type-constructor)))
                          (length es)))
                      (let ([result (apply type-constructor (map eval-type es))])
                        (meta-cond [(fx= (debug-level) 3) (assert (type? result))])
                        result)))]
                  [else (type-error #'e "unknown type")])]
          [(e _ ... . es) (syntax-violation "type checker" "expected (e ...) but got" texpr #'es)]
          [#(e* ...) (list->vector (map eval-type #'(e* ...)))]
          [e
            (if (identifier? #'e)
                (cond [(lookup #'e) => (lambda (type)
                        (if (procedure? type)
                            (if (logbit? 0 (procedure-arity-mask type))
                                (let ([result (type)])
                                  (meta-cond [(fx= (debug-level) 3) (assert (type? result))])
                                  result)
                                (type-error #'e "expected application form for type constructor"))
                            (begin
                              (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                              type)))]
                      [else (type-error #'e "unknown type")])
                (let ([x (datum e)])
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (or (number? x)
                                            (string? x)
                                            (boolean? x)
                                            (char? x)
                                            (fxvector? x)
                                            (flvector? x)
                                            (bytevector? x)
                                            (eof-object? x)))])
                  (datum e)))]))))

  (meta define local-variable-scope (make-parameter '()))

  (meta define (lookup-local id local-variable-scope)
    (meta-cond [(fx= (debug-level) 3) (assert (identifier? id))])
    (cond [(assp (~~> (free-identifier=? <> id)) local-variable-scope) => cdr]
          [else #f]))

  (meta define (type-check-and-compile expr type state)
    (let ([lookup (lookup)])
      (let type-check-and-compile ([expr expr] [type type] [state state])
        (meta-cond [(fx= (debug-level) 3)
                      (assert (type? type))
                      (assert (state? state))])
        (let ([type (lookup-type type state)])
          (syntax-case expr ()
            [() (syntax-violation "type checker" "unknown literal" expr)]
            [(e e* ... . es)
              (cond [(and (identifier? #'e)
                          (not (lookup-local #'e (local-variable-scope)))
                          (let ([r (lookup #'e #'identifier-namespace)])
                            (and r (eq? (car r) 'expander) (cdr r)))) =>
                      (lambda (typed-expander)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (procedure? typed-expander))
                                      (assert (logbit? 3 (procedure-arity-mask typed-expander)))])
                        (typed-expander state type expr))]
                    [else (unless (null? (datum es)) (syntax-error expr "illegal application form"))
                          (let loop ([acc '()] [arg-types '()] [args #'(e* ...)] [state state])
                            (if (null? args)
                                (let-values ([(stx state) (type-check-and-compile #'e (make-function-type (list->vector (reverse arg-types)) type) state)])
                                  (values #`(#,stx #,@(reverse acc)) state))
                                (let ([arg-type (make-meta-type)])
                                  (let-values ([(stx state) (type-check-and-compile (car args) arg-type state)])
                                    (loop (cons stx acc) (cons arg-type arg-types) (cdr args) state)))))])]
            [#(e* ...)
              (cond [(vector? type)
                      (let ([n (length #'(e* ...))])
                        (unless (= n (vector-length type))
                          (type-error expr
                            "expected ~r item~:p in vector literal but got ~r item~:p in"
                            (vector-length type)
                            n)))
                      (let loop ([es #'(e* ...)] [i 0] [state state] [acc '()])
                        (if (null? es)
                            (values #`(quasiquote #(#,@(reverse acc))) state)
                            (let-values ([(stx state) (type-check-and-compile (car es) (vector-ref type i) state)])
                              (loop (cdr es) (fx1+ i) state (cons #`(unquote #,stx) acc)))))]
                    [(Vector? type)
                      (when (number? (vector-ref (data-type-covariants type) 0))
                        (let ([n (length #'(e* ...))])
                          (unless (= n (vector-ref (data-type-covariants type) 0))
                            (type-error expr
                              "expected ~r item~:p in vector literal but got ~r item~:p in"
                              (vector-ref (data-type-covariants type) 0)
                              n))))
                      (let ([type (vector-ref (data-type-covariants type) 1)])
                        (let loop ([es #'(e* ...)] [state state] [acc '()])
                          (if (null? es)
                              (values #`(quasiquote #(#,@(reverse acc))) state)
                              (let-values ([(stx state) (type-check-and-compile (car es) type state)])
                                (loop (cdr es) state (cons #`(unquote #,stx) acc))))))]
                    [else (type-error expr "~a is not inhabited by vector" (write-type type))])]
            [e
              (if (identifier? #'e)
                  (cond [(lookup-local #'e (local-variable-scope)) =>
                          (lambda (variable-type)
                            (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                            (cond [(:> type variable-type state) => (~~> (values #'e <>))]
                                  [else (type-error #'e "~a is not a supertype of ~a in"
                                          (write-type type)
                                          (write-type (lookup-type variable-type state)))]))]
                        [(lookup #'e #'identifier-namespace) =>
                          (lambda (binding)
                            (meta-cond [(fx= (debug-level) 3)
                                          (assert (pair? binding))
                                          (assert (memq (car binding) '(type expander)))])
                            (record-case binding
                              [expander typed-expander (syntax-violation (datum e) "not identifier syntax" #'e)]
                              [type identifier-type
                                (meta-cond [(fx= (debug-level) 3) (assert (type? identifier-type))])
                                (cond [(:> type identifier-type state) => (~~> (values #'e <>))]
                                      [else (type-error #'e "~a is not a supertype of ~a in"
                                              (write-type type)
                                              (write-type (lookup-type identifier-type state)))])]))]
                        [else (syntax-violation "type checker" "untyped identifier" #'e)])
                  (cond [(:> type (datum e) state) => (~~> (values #'e <>))]
                        [else (type-error #'e "~a is not inhabited by" (write-type type))]))])))))

  (define-syntax (: code)
    (syntax-case code ()
      [(_ texpr expr)
        (lambda (rho)
          (parameterize ([lookup rho])
            (let-values ([(stx state) (type-check-and-compile #'expr (eval-type #'texpr) initial-state)])
              (meta-cond [(fx= (debug-level) 3) (assert (state? state))])
              stx)))]))

  (define-typed-syntax (: state type-0 code)
    (syntax-case code ()
      [(_ texpr expr)
        (let ([type-1 (eval-type #'texpr)])
          (meta-cond [(fx= (debug-level) 3) (assert (type? type-1))])
          (cond [(:> type-0 type-1 state) => (~~> (type-check-and-compile #'expr type-1 <>))]
                [else (type-error code "~a is not a supertype of ~a in"
                        (write-type type-0)
                        (write-type type-1))]))]))

  (define-typed-syntax (quote state type code)
    (syntax-case code ()
      [(_ expr)
        (syntax-case #'expr ()
          [() (cond [(:> type '() state) => (~~> (values code <>))]
                    [else (type-error #'expr "~a is not inhabited by null literal"
                            (write-type type))])]
          [(e e* ... . es) todo]
          [#(e* ...) (values code state)]
          [e
            (if (identifier? #'e)
                (cond [(:> type (datum e) state) => (~~> (values code <>))]
                      [else (type-error #'expr "~a is not inhabited by symbol"
                              (write-type type))])
                (type-check-and-compile #'e type state))])]))

  (define-typed-syntax (lambda state type code)
    (syntax-case code ()
      [(_ (arg* ...) body* ... body) (unique-identifiers? #'(arg* ...))
        (let loop ([type type] [state state])
          (let ([type (lookup-type type state)])
            (cond [(meta-type? type)
                    (let ([state (:> type (make-function-type (vector-map (~~> (make-meta-type)) (list->vector #'(arg* ...))) (make-meta-type)) state)])
                      (meta-cond [(fx= (debug-level) 3) (assert (state? state))])
                      (loop type state))]
                  [(function-type? type)
                    (unless (= (vector-length (function-type-parameter-types type)) (length #'(arg* ...)))
                      (syntax-case code ()
                        [(m args _ ...)
                          (syntax-violation (datum m)
                            (format #f "expected ~r parameter~:p but lambda literal has ~r in"
                              (vector-length (function-type-parameter-types type))
                              (length #'(arg* ...)))
                            #'args)]))
                    (parameterize ([local-variable-scope
                                      (fold-left
                                        (lambda (local-variable-scope arg type)
                                          `([,arg . ,type] ,@local-variable-scope))
                                        (local-variable-scope)
                                        #'(arg* ...)
                                        (vector->list (function-type-parameter-types type)))])
                      (let loop ([acc '()] [state state] [bodies #'(body* ...)])
                        (if (null? bodies)
                            (let-values ([(stx state) (type-check-and-compile #'body (function-type-return-type type) state)])
                              (values #`(lambda (arg* ...) #,@(reverse (cons stx acc))) state))
                            (let-values ([(stx state) (type-check-and-compile (car bodies) (make-meta-type) state)])
                              (loop (cons stx acc) state (cdr bodies))))))]
                  [else (type-error code "~a does not inhabit function" (write-type type))])))])))
