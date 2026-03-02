#!chezscheme

(library (language types)
  (export (rename [core:the-type-void the-type-void])
          the-type-number
          the-type-exact-number)

  (import (chezscheme)
          (prefix (language types core) core:)
          (dbg))

  (define the-type-number
    (core:super-type
      (lambda (t state)
        (cond [(eq? t the-type-number) state]
              [(and (core:base-type? t)
                    (number? (core:base-type-value t)))
                state]
              [else #f]))))

  (define the-type-exact-number
    (core:super-type
      (lambda (t state)
        (cond [(and (core:base-type? t)
                    (number? (core:base-type-value t))
                    (exact? (core:base-type-value t)))
                state]
              [else #f]))
      `[lte . ,(lambda (t state)
                  (cond [(eq? t the-type-exact-number) state]
                        [(eq? t the-type-number) state]
                        [else #f]))])))
