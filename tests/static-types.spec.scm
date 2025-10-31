#!chezscheme

(import (chezscheme)
        (static-types)
        (static-analysis)
        (dbg))

(static-analysis-time-run
  (print-gensym 'pretty))

(meta define-record-type map-type
  [parent type]
  [fields key-type val-type])

(static-analysis-time-run
  (extend-method-type>=? (record-type-descriptor map-type)
    (lambda (t0 t1)
      (and
        (map-type? t1)
        (type>=? (map-type-key-type t1) (map-type-key-type t0))
        (type>=? (map-type-val-type t0) (map-type-val-type t1))))))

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
  (assert (type>=? (make-vec-type str) (make-vec-type str)))
  (assert (not (type>=? (make-vec-type str) (make-vec-type char))))
  (assert (type>=? (make-vec-type str) (vector str str)))
  (assert (type>=? (make-vec-type str) (vector)))
  (assert (not (type>=? (make-vec-type str) (vector str str floating))))
  (assert (not (type>=? (vector str str) (make-vec-type str)))))

(static-analysis-time-run
  (assert (type>=? (make-map-type str integer) (make-map-type str integer)))
  (assert (type>=? (make-map-type "yo" integer) (make-map-type str 3)))
  (assert (type>=? (make-map-type (vector str str) integer) (make-map-type (make-vec-type str) 3))))

(static-analysis-time-run
  (assert (type>=? (make-sum-type (list)) (make-sum-type (list))))
  (assert (type>=? (make-sum-type (list integer)) (make-sum-type (list integer))))
  (assert (type>=? (make-sum-type (list integer)) (make-sum-type (list))))
  (assert (not (type>=? (make-sum-type (list)) (make-sum-type (list integer)))))
  (assert (type>=? (make-sum-type (list integer floating)) (make-sum-type (list floating integer)))))
