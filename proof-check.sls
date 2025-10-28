#!chezscheme

(library (proof-check)
  (export allowed-effects
          effect-activation!
          effect-deactivation!
          ensure-active-effect
          ensure-inactive-effect
          prove!
          disprove!
          set-type-of!
          nth-arg-check
          define-type-predicate
          define-type-accessor
          effect)

  (import (chezscheme)
          (prefix (proof-check core) core:)
          (only (amb) amb)
          (dbg))

  (meta define allowed-effects-context (make-parameter #t))

  (meta define (allowed-effects) (allowed-effects-context))

  (meta define (location)
    (syntax-case (core:location) ()
      [(x _ ...) #'x]
      [x #'x]))

  (meta define (effect-activation! who effect)
    (if (member effect (core:active-effects))
        (core:proof-violation who (location) #f "duplicate effect ~s activation by" effect)
        (core:activate-effect! effect)))

  (meta define (effect-deactivation! who effect)
    (if (member effect (core:active-effects))
        (core:deactivate-effect! effect)
        (core:proof-violation who (location) #f "deactivation of non-active effect ~s by" effect)))

  (meta define (ensure-active-effect who effect)
    (unless (member effect (core:active-effects))
      (core:proof-violation who (location) #f "effect ~s must be active for" effect)))

  (meta define (ensure-inactive-effect who effect)
    (when (member effect (core:active-effects))
      (core:proof-violation who (location) #f "effect ~s must be inactive for" effect)))

  (meta define (prove! who proof)
    (cond [(member proof (core:disproofs)) (core:proof-violation who (location) #f "~s is disproven" proof)]
          [(not (member proof (core:proofs))) (core:prove! proof)]))

  (meta define (disprove! who disproof)
    (cond [(member disproof (core:proofs)) (core:proof-violation who (location) #f "~s is proven" disproof)]
          [(not (member disproof (core:disproofs))) (core:disprove! disproof)]))

  (meta define (set-type-of! who name type)
    (cond [(assoc name (core:types)) =>
            (lambda (name/type)
              (unless (equal? (cdr name/type) type)
                (core:proof-violation who (location) #f "type of ~s is bound to ~s and can not be rebound to ~s" name (cdr name/type) type)))]
          [(member (cons name type) (core:not-types))
            (core:proof-violation who (location) #f "type of ~s can't be bound to ~s" name type)]
          [else (core:set-type-of! name type)]))

  (define-syntax nth-arg-check
    (syntax-rules ()
      [(_ who n p x)
        (unless (p x)
          (let ([location (core:location)])
            (if (identifier? location)
                (core:proof-violation who location #f "expected ~s but got ~s in" '(p x) x)
                (core:proof-violation who (list-ref (syntax->list location) n) #f "expected ~s but got" 'p))))]))

  (define-syntax define-type-predicate
    (syntax-rules ()
      [(_ predicate-name type-id runtime-predicate)
        (core:define-axiom (predicate-name x)
          (let ([id type-id])
            (if (core:dynamic-input? x)
                (let ([name (core:dynamic-input-name x)])
                  (cond [(assoc name (core:types)) => (lambda (name/type) (equal? (cdr name/type) id))]
                        [(member (cons name id) (core:not-types)) #f]
                        [else (let ([result (amb #t #f)])
                                (if result
                                    (core:set-type-of! name id)
                                    (core:set-not-type-of! name id))
                                result)]))
                (runtime-predicate x)))
          (runtime-predicate x))]))

  (define-syntax define-type-accessor
    (syntax-rules ()
      [(_ record-name field-name (accessor-name x) body* ...)
        (and (identifier? #'record-name) (identifier? #'field-name) (identifier? #'accessor-name) (identifier? #'x))
        (let-syntax ([idx (lambda (code)
                            (let ([field-names (record-type-field-names (record-type-descriptor record-name))])
                              (do ([i (sub1 (vector-length field-names)) (sub1 i)])
                                  ((or (negative? i) (symbol=? 'field-name (vector-ref field-names i)))
                                    (if (negative? i)
                                        (syntax-violation 'define-type-accessor "no such field" #'record-name #'field-name)
                                        i)))))])
          (core:define-axiom (accessor-name e)
            (if (core:dynamic-input? e)
                (let ([x (core:dynamic-input-name e)])
                  (begin body* ... (core:make-dynamic-input `(,(record-type-descriptor record-name) field-name ,x))))
                ((record-accessor (record-type-descriptor record-name) (idx)) e))
            ((record-accessor (record-type-descriptor record-name) (idx)) e)))]))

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
