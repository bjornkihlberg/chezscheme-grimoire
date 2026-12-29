#!chezscheme

(library (language typed)
  (export :)

  (import (chezscheme)
          (language typed core)
          (static-analysis type-checker simple)
          (only (utilities) ~~> ~>)
          (dbg))

  (meta define variable-namespace)
  (meta define typed-expander-namespace)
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

  (meta define (eval-type texpr)
    (let* ([lookup (lookup)] [lookup (lambda (id) (lookup id #'type-namespace))])
      (syntax-case texpr (quote)
        [() todo]
        [(quote _ ... . _)
          (syntax-case texpr ()
            [(_ e) (null? (datum e)) #'e]
            [_ todo])]
        [(e e* ... . es) todo]
        [#(e* ...) todo]
        [e
          (if (identifier? #'e)
              (cond [(lookup #'e) => (lambda (type)
                      (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                      type)]
                    [else todo])
              (datum e))])))

  (meta define (type-check-and-compile expr type state)
    (let ([lookup (lookup)])
      (let type-check-and-compile ([expr expr] [type type] [state state])
        (meta-cond [(fx= (debug-level) 3)
                      (assert (type? type))
                      (assert (state? state))])
        (syntax-case expr (quote)
          [() (syntax-violation "type checker" "unknown literal" expr)]
          [(quote _ ... . _)
            (syntax-case expr ()
              [(_ e) (null? (datum e))
                (cond [(:> type '() state) => (~~> (values expr type <>))]
                      [else todo])]
              [_ todo])]
          [(e e* ... . es) todo]
          [#(e* ...) todo]
          [e
            (if (identifier? #'e)
                todo
                (cond [(:> type (datum e) state) => (~~> (values #'e type <>))]
                      [else (type-error #'e "~a does not inhabit" (write-type type))]))]))))

  (define-syntax (: code)
    (syntax-case code ()
      [(_ texpr expr)
        (lambda (rho)
          (parameterize ([lookup rho])
            (let-values ([(stx type state) (type-check-and-compile #'expr (eval-type #'texpr) initial-state)])
              (meta-cond [(fx= (debug-level) 3)
                            (assert (type? type))
                            (assert (state? state))])
              stx)))])))
