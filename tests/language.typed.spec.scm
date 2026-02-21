#!chezscheme

(import (chezscheme)
        (dbg))

(print-gensym 'pretty)

(define typed-language-environment
  (environment
    '(chezscheme)
    '(language typed)
    '(prefix (unification) unification:)))

(define (expand-typed-language expression)
  (expand expression typed-language-environment))

(assert (equal? (expand-typed-language '(: 2 2))
                2))

(guard (e [(and (syntax-violation? e) (message-condition? e))
            (assert (not (syntax-violation-subform e)))
            (assert (equal? (condition-message e)
                            "expected 3 but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            2))]
          [else (assert #f)])
  (expand-typed-language '(: 3 2))
  (assert #f))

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
