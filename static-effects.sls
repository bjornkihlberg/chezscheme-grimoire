#!chezscheme

(library (static-effects)
  (export effect
          activate!
          deactivate!
          active?
          assert-active
          assert-inactive)

  (import (chezscheme)
          (prefix (static-analysis) core:))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (define-syntax linear-effect-context-key (identifier-syntax '#:linear-effect-context-key))

  (meta define (get-active-linear-effects)
    (cond [(symbol-hashtable-ref-cell
            (core:get-static-analysis-context-state)
            linear-effect-context-key) => cdr]
          [else '()]))

  (meta define (activate! effect . effects)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      linear-effect-context-key
      (lambda (active-linear-effects)
        (fold-left
          (lambda (active-linear-effects effect)
            (if (member effect active-linear-effects)
                (syntax-violation (or (core:who) 'activate!)
                  (format "activation of active effect ~s by" effect)
                  (core:where))
                (cons effect active-linear-effects)))
          active-linear-effects
          (cons effect effects)))
      '()))

  (meta define (deactivate! effect . effects)
    (symbol-hashtable-update!
      (core:get-static-analysis-context-state)
      linear-effect-context-key
      (lambda (active-linear-effects)
        (fold-left
          (lambda (active-linear-effects effect)
            (if (member effect active-linear-effects)
                (remove effect active-linear-effects)
                (syntax-violation (or (core:who) 'deactivate!)
                  (format "deactivation of non-active effect ~s by" effect)
                  (core:where))))
          active-linear-effects
          (cons effect effects)))
      '()))

  (meta define (active? effect . effects)
    (let ([active-linear-effects (get-active-linear-effects)])
      (pair? (for-all (lambda (effect) (member effect active-linear-effects)) (cons effect effects)))))

  (meta define (assert-active effect . effects)
    (define active-linear-effects (get-active-linear-effects))
    (for-each
      (lambda (effect)
        (unless (member effect active-linear-effects)
          (syntax-violation (or (core:who) 'assert-active)
            (format "effect ~s must be active for" effect)
            (core:where))))
      (cons effect effects)))

  (meta define (assert-inactive effect . effects)
    (define active-linear-effects (get-active-linear-effects))
    (for-each
      (lambda (effect)
        (when (member effect active-linear-effects)
          (syntax-violation (or (core:who) 'assert-inactive)
            (format "effect ~s must be inactive for" effect)
            (core:where))))
      (cons effect effects)))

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
