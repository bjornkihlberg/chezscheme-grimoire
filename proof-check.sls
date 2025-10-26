#!chezscheme

(library (proof-check)
  (export allowed-effects
          effect-activation!
          effect-deactivation!
          ensure-active-effect
          ensure-inactive-effect
          nth-arg-check
          effect)

  (import (chezscheme)
          (prefix (proof-check core) core:)
          (dbg))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (meta define (effect-activation! who effect)
    (if (member effect (core:active-effects))
        (let ([location (core:location)])
          (core:proof-violation who
            (if (identifier? location) location (car (syntax->list location)))
            #f "duplicate effect ~s activation by" effect))
        (core:activate-effect! effect)))

  (meta define (effect-deactivation! who effect)
    (if (member effect (core:active-effects))
        (core:deactivate-effect! effect)
        (let ([location (core:location)])
          (core:proof-violation who
            (if (identifier? location) location (car (syntax->list location)))
            #f "deactivation of non-active effect ~s by" effect))))

  (meta define (ensure-active-effect who effect)
    (unless (member effect (core:active-effects))
      (let ([location (core:location)])
        (core:proof-violation who
          (if (identifier? location) location (car (syntax->list location)))
          #f "effect ~s must be active for" effect))))

  (meta define (ensure-inactive-effect who effect)
    (when (member effect (core:active-effects))
      (let ([location (core:location)])
        (core:proof-violation who
          (if (identifier? location) location (car (syntax->list location)))
          #f "effect ~s must be inactive for" effect))))

  (define-syntax nth-arg-check
    (syntax-rules ()
      [(_ who n p x)
        (unless (p x)
          (let ([location (core:location)])
            (if (identifier? location)
                (core:proof-violation who location #f "expected ~s but got ~s in" '(p x) x)
                (core:proof-violation who (list-ref (syntax->list location) n) #f "expected ~s but got" 'p))))]))

  (define-syntax (effect code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ _ body body* ...) (not (lookup #'core:compile-time?)) #'(let () body body* ...)]
        [(m #t body body* ...)
          #'(let ([aes (allowed-effects)])
              (unless (eq? aes #t) (core:proof-violation 'effect #'m #f "any effect is not allowed, only effects ~s are allowed" aes))
              body body* ...)]
        [(m (allowed ...) body body* ...)
          #'(let ([aes (allowed-effects)] [es '(allowed ...)])
              (unless (eq? aes #t)
                (for-each
                  (lambda (e) (unless (member e aes) (core:proof-violation 'effect #'m #f "effect ~s is not allowed, only effects ~s are allowed" e aes)))
                  es))
              (parameterize ([allowed-effects-context es])
                body body* ...))]))))
