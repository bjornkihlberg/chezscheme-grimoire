#!chezscheme

(library (proof-check)
  (export allowed-effects
          effect)

  (import (chezscheme)
          (proof-check core)
          (dbg))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (define-syntax (effect code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ _ body body* ...) (not (lookup #'compile-time?)) #'(let () body body* ...)]
        [(_ #t body body* ...)
          #'(let ([aes (allowed-effects)])
              (unless (eq? aes #t) (proof-violation 'effect "any effect is not allowed, only effects ~s are allowed" aes))
              body body* ...)]
        [(_ (allowed ...) body body* ...)
          #'(let ([aes (allowed-effects)] [es '(allowed ...)])
              (unless (eq? aes #t)
                (for-each
                  (lambda (e) (unless (member e aes) (proof-violation 'effect "effect ~s is not allowed, only effects ~s are allowed" e aes)))
                  es))
              (parameterize ([allowed-effects-context es])
                body body* ...))]))))
