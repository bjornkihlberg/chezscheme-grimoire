#!chezscheme

(library (static-effects)
  (export effect)

  (import (chezscheme)
          (prefix (static-analysis) core:))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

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
