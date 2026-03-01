#!chezscheme

(library (language types)
  (export (rename [core:the-type-void the-type-void]))

  (import (chezscheme)
          (prefix (language types core) core:)
          (dbg)))
