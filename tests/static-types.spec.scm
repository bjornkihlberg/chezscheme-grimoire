#!chezscheme

(import (chezscheme)
        (static-types)
        (static-analysis)
        (dbg))

(print-gensym 'pretty)

(static-analysis-time-run
  (let ([x (make-dynamic-input '#:huey)])
    (with-fresh-static-analysis-context
      (assert (type>=? x x))
      (assert (not (lookup-type (dynamic-input-name x))))
      (eq? (set-type-of! (dynamic-input-name x) 44) (void))
      (assert (equal? (lookup-type (dynamic-input-name x)) 44)))
    (assert (not (lookup-type (dynamic-input-name x))))))
