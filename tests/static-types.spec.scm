#!chezscheme

(import (chezscheme)
        (static-types)
        (static-analysis)
        (dbg))

(static-analysis-time-run
  (print-gensym 'pretty))

(let-syntax ([sum-id (identifier-syntax '#:sum)])
  (meta define (make-sum-type . alternatives)
    (make-type sum-id alternatives
      (lambda (t) (and
                    (type? t)
                    (if (eq? (type-identifier t) sum-id)
                        (for-all (lambda (t1) (exists (lambda (t0) (type>=? t0 t1)) alternatives)) (type-arguments t))
                        (exists (lambda (t0) (type>=? t0 t)) alternatives)))))))

(let-syntax ([integer-id (identifier-syntax '#:integer)])
  (meta define integer
    (make-type integer-id '()
      (lambda (t) (or (and (integer? t) (exact? t))
                      (and (type? t) (eq? (type-identifier t) integer-id)))))))

(let-syntax ([floating-id (identifier-syntax '#:floating)])
  (meta define floating
    (make-type floating-id '()
      (lambda (t) (or (and (real? t) (inexact? t))
                      (and (type? t) (eq? (type-identifier t) floating-id)))))))

(let-syntax ([str-id (identifier-syntax '#:str)])
  (meta define str
    (make-type str-id '()
      (lambda (t) (or (string? t)
                      (and (type? t) (eq? (type-identifier t) str-id)))))))

(let-syntax ([char-id (identifier-syntax '#:char)])
  (meta define char
    (make-type char-id '()
      (lambda (t) (or (char? t)
                      (and (type? t) (eq? (type-identifier t) char-id)))))))

(let-syntax ([vu8-id (identifier-syntax '#:vu8)])
  (meta define vu8
    (make-type vu8-id '()
      (lambda (t) (or (bytevector? t)
                      (and (type? t) (eq? (type-identifier t) vu8-id)))))))

(let-syntax ([vfl-id (identifier-syntax '#:vfl)])
  (meta define vfl
    (make-type vfl-id '()
      (lambda (t) (or (flvector? t)
                      (and (type? t) (eq? (type-identifier t) vfl-id)))))))

(let-syntax ([vfx-id (identifier-syntax '#:vfx)])
  (meta define vfx
    (make-type vfx-id '()
      (lambda (t) (or (fxvector? t)
                      (and (type? t) (eq? (type-identifier t) vfx-id)))))))

(let-syntax ([sym-id (identifier-syntax '#:sym)])
  (meta define sym
    (make-type sym-id '()
      (lambda (t) (or (fxvector? t)
                      (and (type? t) (eq? (type-identifier t) sym-id)))))))

(let-syntax ([vec-id (identifier-syntax '#:vec)])
  (meta define (make-vec-type a)
    (make-type vec-id (list a)
      (lambda (t) (or (and (vector? t) (for-all (lambda (t) (type>=? a t)) (vector->list t)))
                      (and
                        (type? t)
                        (eq? (type-identifier t) vec-id)
                        (type>=? a (car (type-arguments t)))))))))

(let-syntax ([map-id (identifier-syntax '#:map)])
  (meta define (make-map-type k v)
    (make-type map-id (list k v)
      (lambda (t) (and
                    (type? t)
                    (eq? (type-identifier t) map-id)
                    (type>=? (car (type-arguments t)) k)
                    (type>=? v (cadr (type-arguments t))))))))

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
  (assert (type>=? (make-sum-type) (make-sum-type)))
  (assert (type>=? (make-sum-type integer) (make-sum-type integer)))
  (assert (type>=? (make-sum-type integer) (make-sum-type)))
  (assert (not (type>=? (make-sum-type) (make-sum-type integer))))
  (assert (type>=? (make-sum-type integer floating) (make-sum-type floating integer))))
