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

(let ([e #'#:e])
  (guard (e [else (assert (type-condition? e))
                  (assert (syntax-violation? e))
                  (assert (who-condition? e))
                  (assert (message-condition? e))
                  (assert (irritants-condition? e))
                  (assert (format-condition? e))])
    (raise (type-error e "hey ~a lets ~a ~s" "ho" "go"))
    (assert #f)))
