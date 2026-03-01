#!chezscheme

(library (language types)
  (export (rename [core:the-type-void the-type-void])
          the-type-number
          the-type-exact-number)

  (import (chezscheme)
          (prefix (language types core) core:)
          (dbg))

  (define the-type-number-identifier '#:the-type-number)
  (define the-type-number
    (core:super-type
      the-type-number-identifier #f
      (lambda (t state)
        (and
          (cond [(core:super-type? t) (eq? (core:super-type-identifier t) the-type-number-identifier)]
                [(core:base-type? t) (number? (core:base-type-value t))]
                [else #f])
          state))))

  (define the-type-exact-number-identifier '#:the-type-exact-number)
  (define the-type-exact-number
    (core:super-type
      the-type-exact-number-identifier #f
      (lambda (t state)
        (and
          (cond [(core:base-type? t)
                  (let ([x (core:base-type-value t)])
                    (and (number? x) (exact? x)))]
                [else #f])
          state))
      (lambda (t state)
        (and
          (cond [(core:super-type? t)
                  (let ([id (core:super-type-identifier t)])
                    (or (eq? id the-type-exact-number-identifier)
                        (eq? id the-type-number-identifier)))]
                [else #f])
          state)))))
