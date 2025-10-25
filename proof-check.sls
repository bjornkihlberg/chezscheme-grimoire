#!chezscheme

(library (proof-check)
  (export allowed-effects
          safe-effect-activation!
          safe-effect-deactivation!
          effect)

  (import (chezscheme)
          (prefix (proof-check core) core:)
          (dbg))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (meta define (safe-effect-activation! who effect)
    (if (member effect (core:active-effects))
        (core:proof-violation who "effect ~s is already active" effect)
        (core:activate-effect! effect)))

  (meta define (safe-effect-deactivation! who effect)
    (if (member effect (core:active-effects))
        (core:deactivate-effect! effect)
        (core:proof-violation who "effect ~s is not active" effect)))

  (define-syntax (effect code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ _ body body* ...) (not (lookup #'core:compile-time?)) #'(let () body body* ...)]
        [(_ #t body body* ...)
          #'(let ([aes (allowed-effects)])
              (unless (eq? aes #t) (core:proof-violation 'effect "any effect is not allowed, only effects ~s are allowed" aes))
              body body* ...)]
        [(_ (allowed ...) body body* ...)
          #'(let ([aes (allowed-effects)] [es '(allowed ...)])
              (unless (eq? aes #t)
                (for-each
                  (lambda (e) (unless (member e aes) (core:proof-violation 'effect "effect ~s is not allowed, only effects ~s are allowed" e aes)))
                  es))
              (parameterize ([allowed-effects-context es])
                body body* ...))]))))
