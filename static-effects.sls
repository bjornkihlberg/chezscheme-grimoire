#!chezscheme

(library (static-effects)
  (export effect
          activate-linear-effects!
          deactivate-linear-effects!)

  (import (chezscheme)
          (prefix (static-analysis) core:))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (define-syntax linear-effect-context-key (identifier-syntax '#:linear-effect-context-key))

  (meta define (activate-linear-effects! effect . effects)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      linear-effect-context-key
      (lambda (active-linear-effects)
        (fold-left
          (lambda (active-linear-effects effect)
            (if (member effect active-linear-effects)
                (syntax-violation (core:who) (format "activation of active effect ~s by" effect) (core:where))
                (cons effect active-linear-effects)))
          active-linear-effects
          (cons effect effects)))
      '()))

  (meta define (deactivate-linear-effects! effect . effects)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      linear-effect-context-key
      (lambda (active-linear-effects)
        (fold-left
          (lambda (active-linear-effects effect)
            (if (member effect active-linear-effects)
                (remove effect active-linear-effects)
                (syntax-violation (core:who) (format "deactivation of non-active effect ~s by" effect) (core:where))))
          active-linear-effects
          (cons effect effects)))
      '()))

  (define-syntax (effect code)
    (lambda (lookup)
      (syntax-case code ()
        [(_ _ body body* ...) (not (lookup #'core:compile-time?)) #'(let () body body* ...)]
        [(m e body body* ...) (eq? (datum e) #t)
          #`(let ([aes (allowed-effects)])
              (unless (eq? aes #t)
                (syntax-violation 'effect (format "only effects ~s are allowed but got" aes) #'#,code #'e))
              body body* ...)]
        [(m alloweds body body* ...)
          #`(let ([aes (allowed-effects)] [es (list . alloweds)])
              (unless (eq? aes #t)
                (for-each
                  (lambda (e) (unless (member e aes)
                                (syntax-violation 'effect
                                  (format "only effects ~s are allowed but got ~s in" aes es)
                                  #'#,code)))
                  es))
              (parameterize ([allowed-effects-context es])
                body body* ...))]))))
