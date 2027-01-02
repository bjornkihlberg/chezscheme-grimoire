#!chezscheme

(library (typed)
  (export : quote lambda)

  (import (chezscheme)
          (static-analysis type-checker simple)
          (typed core)
          (only (utilities) ~~> unique-identifiers?)
          (dbg))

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
              body body* ...)))]))

  (define-syntax (define-data-type code)
    (syntax-case code ()
      [(_ (name arg* ...)) (and (identifier? #'name) (unique-identifiers? #'(arg* ...)))
        (begin
          (with-syntax ([name-id (datum->syntax #'name (gensym (symbol->string (datum name))))]
                        [name? (datum->syntax #'name (string->symbol (string-append (symbol->string (datum name)) "?")))]
                        [(name-arg* ...) (map (~~> (datum->syntax #'name (string->symbol (string-append (symbol->string (datum name)) "-" (symbol->string (syntax->datum <>))))))
                                        #'(arg* ...))]
                        [(ix* ...) (iota (length #'(arg* ...)))])
            #'(begin
                (meta define (name? obj) (and (data-type? obj) (symbol=? (data-type-id obj) 'name-id)))
                (meta define (name-arg* obj)
                  (meta-cond [(zero? (optimize-level))
                                (unless (name? obj)
                                  (assertion-violationf 'name-arg*
                                    "expected ~s but got ~s"
                                    'name?
                                    obj))])
                  (vector-ref (data-type-covariants obj) ix*))
                ...
                (meta define (name arg* ...) (make-data-type 'name-id (vector arg* ...)))
                (define-property name type-namespace name))))]))

  (define-syntax (: code)
    (syntax-case code ()
      [(_ texpr expr)
        (lambda (rho)
          (parameterize ([lookup rho])
            (let-values ([(stx state) (compile-typed #'expr (eval-type #'texpr) initial-state)])
              (meta-cond [(fx= (debug-level) 3) (assert (state? state))])
              stx)))]))

  (define-typed-syntax (: state type-0 code)
    (syntax-case code ()
      [(_ texpr expr)
        (let ([type-1 (eval-type #'texpr)])
          (meta-cond [(fx= (debug-level) 3) (assert (type? type-1))])
          (cond [(:> type-0 type-1 state) => (~~> (compile-typed #'expr type-1 <>))]
                [else (type-error code "~a is not a supertype of ~a in"
                        (write-type type-0)
                        (write-type type-1))]))]))

  (define-typed-syntax (quote state type code)
    (values
      code
      (syntax-case code ()
        [(_ expr)
          (let loop ([state state] [type type] [expr #'expr])
            (syntax-case expr ()
              [() (or (:> type '() state)
                      (type-error expr "~a is not inhabited by null literal" (write-type type)))]
              [(_ _ ... . _) (syntax-violation 'quote "not yet supported quoted pairs" expr)]
              [#(e* ...)
                (cond [(Vector? type)
                        (when (number? (vector-ref (data-type-covariants type) 0))
                          (let ([n0 (vector-ref (data-type-covariants type) 0)]
                                [n1 (length #'(e* ...))])
                            (unless (= n0 n1)
                              (type-error expr "~a is not inhabited by ~r-vector literal"
                                (write-type type)
                                n1))))
                        (let ([type (vector-ref (data-type-covariants type) 1)])
                          (let inner-loop ([state state] [es #'(e* ...)])
                            (if (null? es)
                                state
                                (let-values ([(#:stx state) (loop state type (car es))])
                                  (inner-loop state (cdr es))))))]
                      [(vector? type)
                        (let ([n0 (vector-length type)]
                              [n1 (length #'(e* ...))])
                          (unless (= n0 n1)
                            (type-error expr "~a is not inhabited by ~r-vector literal"
                              (write-type type)
                              n1)))
                        (let inner-loop ([state state] [es #'(e* ...)] [ts (vector->list type)])
                          (if (null? es)
                              state
                              (let-values ([(#:stx state) (loop state (car ts) (car es))])
                                (inner-loop state (cdr es) (cdr ts)))))]
                      [else (type-error expr "~a is not inhabited by vector literal"
                              (write-type type))])]
              [e
                (if (identifier? #'e)
                    (or (:> type (datum e) state)
                        (type-error expr "~a is not inhabited by symbol" (write-type type)))
                    (compile-typed #'e type state))]))])))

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
                    (let ([n0 (vector-length (function-type-parameter-types type))]
                          [n1 (length #'(arg* ...))])
                      (unless (= n0 n1)
                        (syntax-violation (datum m)
                          (format #f "expected ~r parameter~:p but lambda literal has ~r in" n0 n1)
                          (list-ref (syntax->list code) 1))))
                    (parameterize ([local-variable-scope
                                      (fold-left
                                        (lambda (local-variable-scope arg type)
                                          `([,arg . ,type] ,@local-variable-scope))
                                        (local-variable-scope)
                                        #'(arg* ...)
                                        (vector->list (function-type-parameter-types type)))])
                      (let loop ([acc '()] [state state] [bodies #'(body* ...)])
                        (if (null? bodies)
                            (let-values ([(stx state) (compile-typed #'body (function-type-return-type type) state)])
                              (values #`(lambda (arg* ...) #,@(reverse (cons stx acc))) state))
                            (let-values ([(stx state) (compile-typed (car bodies) (make-meta-type) state)])
                              (loop (cons stx acc) state (cdr bodies))))))]
                  [else (type-error code "~a does not inhabit function" (write-type type))])))]))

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
  
  (export Void))
