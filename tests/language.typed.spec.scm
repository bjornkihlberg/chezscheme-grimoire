#!chezscheme

(import (chezscheme)
        (dbg))

(print-gensym 'pretty)

(define typed-language-environment
  (environment
    '(except (chezscheme) let)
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
                  (assert (equal? (condition-message e)
                                  msg))
                  (assert (equal? (syntax->datum (syntax-violation-form e))
                                  irritant))]
                [else (assert #f)])
        (expand-typed-language 'expression)
        (assert #f))]))

(expect-type-error "expected 3 but got" 2
  (: 3 2))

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
