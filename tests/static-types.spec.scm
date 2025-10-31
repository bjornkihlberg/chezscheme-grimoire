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

(static-analysis-time-run
  (assert (type>=? 4 4))
  (assert (not (type>=? floating 4)))
  (assert (type>=? floating 3.14))
  (assert (type>=? integer 314))
  (assert (type>=? str "yo"))
  (assert (type>=? str str))
  (assert (type>=? char #\t))
  (assert (type>=? char char))
  (assert (type>=? 'huey 'huey)))

(static-analysis-time-run
  (assert (type>=? (make-vec-type string) (make-vec-type string)))
  (assert (not (type>=? (make-vec-type string) (make-vec-type char))))
  (assert (type>=? (make-vec-type string) (vector string string)))
  (assert (type>=? (make-vec-type string) (vector)))
  (assert (not (type>=? (make-vec-type string) (vector string string floating))))
  (assert (not (type>=? (vector string string) (make-vec-type string)))))
