#!chezscheme

(import (chezscheme)
        (typed core)
        (static-analysis type-checker simple)
        (dbg))

(parameterize ([local-variable-scope '()])
  (assert (not (lookup-local #'#:x))))

(let ([x #'#:x]
      [t0 (make-skolem-type)]
      [t1 (make-skolem-type)])
  (parameterize ([local-variable-scope `([,x . ,t0] [,x . ,t1])])
    (assert (not (lookup-local #'#:x)))
    (assert (eq? (lookup-local x) t0))))
