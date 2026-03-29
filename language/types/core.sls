#!chezscheme

(library (language types core)
  (export type>=
          type
          type?
          type-hash
          make-type-var
          type-var?
          make-one-of
          one-of?
          one-of-types)

  (import (chezscheme)
          (dbg))

  (define-record-type type
    [fields hash])

  (define-record-type type-var
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(zero? (optimize-level))
                                (assert (procedure? identifier))
                                (assert (logbit? 0 (procedure-arity-mask identifier)))])
                  (new identifier)))])

  (define-record-type one-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda (type0 type1 . types)
                  (let ([types (cons* type0 type1 types)])
                    (meta-cond [(zero? (optimize-level))
                                  (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                            types)])
                    ((new (equal-hash (cons '#:one-of (sort > (map equal-hash types))))) types))))])

  (define-record-type all-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(zero? (optimize-level))
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  ((new (equal-hash (cons '#:all-of (sort > (map equal-hash types))))) types)))])

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 '())]
      [(t0 t1 state)
        (let type>= ([t0 t0] [t1 t1] [state state])
          (assert (or (type-var? t0) (type? t0)))
          (assert (or (type-var? t1) (type? t1)))
          (assert (list? state))
          todo)]))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (type-hash r)))

  (record-type-hash-procedure (record-type-descriptor type-var)
    (lambda (r #:hash) (equal-hash (cons '#:type-var (force (type-var-identifier r))))))
  
  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (= (type-hash a) (type-hash b)))))
