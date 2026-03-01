#!chezscheme

(library (language types)
  (export (rename [core:the-type-void the-type-void]))

  (import (chezscheme)
          (prefix (language types core) core:)
          (dbg))

  (export the-type-number)

  (define the-type-number
    (core:super-type
      '#:the-type-number
      (lambda (t) (and (core:base-type? t) (number? (core:base-type-value t))))
      #f)))
