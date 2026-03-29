#!chezscheme

(library (language types core)
  (export type>=
          type
          type?
          type-hash
          ground?
          make-type-var
          type-var?
          make-top-type
          top-type?
          make-bottom-type
          bottom-type?
          make-one-of
          one-of?
          one-of-types
          ground-type-hierarchy
          type>=/walk)

  (import (chezscheme)
          (only (hash-map)
            hash-map?
            hash-map-empty
            hash-map-lookup
            hash-map-insert)
          (dbg))

  (define-record-type type
    [fields hash ground?]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(hash) (make hash #t)]
                    [(hash ground?)
                      (meta-cond [(zero? (optimize-level))
                                    (assert (number? hash))
                                    (assert (exact? hash))
                                    (assert (positive? hash))
                                    (assert (boolean? ground?))])
                      (new hash ground?)])))])

  (define-record-type type-var
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(zero? (optimize-level))
                                (assert (procedure? identifier))
                                (assert (logbit? 0 (procedure-arity-mask identifier)))])
                  (new identifier)))])

  (define (ground? type)
    (meta-cond [(zero? (optimize-level)) (assert (or (type-var? type) (type? type)))])
    (and (type? type) (type-ground? type)))

  (define-record-type top-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:top-type) #t)))])

  (define-record-type bottom-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:bottom-type) #t)))])

  (define-record-type one-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(zero? (optimize-level))
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  ((new (equal-hash (cons '#:one-of (sort > (map equal-hash types)))) (for-all ground? types)) types)))])

  (define-record-type all-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(zero? (optimize-level))
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  ((new (equal-hash (cons '#:all-of (sort > (map equal-hash types)))) (for-all ground? types)) types)))])

  (define ground-type-hierarchy
    (meta-cond
      [(zero? (optimize-level))
        (make-parameter #f
          (lambda (ground-type-hierarchy)
            (and ground-type-hierarchy
              (begin
                (assert (procedure? ground-type-hierarchy))
                (assert (logbit? 2 (procedure-arity-mask ground-type-hierarchy)))
                (lambda (t0 t1)
                  (assert (type? t0))
                  (assert (type-ground? t0))
                  (assert (type? t1))
                  (assert (type-ground? t1))
                  (let ([result (ground-type-hierarchy t0 t1)])
                    (assert (memq result '(= != > < >= <=)))
                    result))))))]
      [else (make-parameter #f)]))

  (define type>=/walk
    (make-parameter #f))

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 hash-map-empty)]
      [(t0 t1 state)
        (let ([ground-type-hierarchy (ground-type-hierarchy)]
              [type>=/walk (type>=/walk)])
          (let type>= ([t0 t0] [t1 t1] [state state])
            (assert (or (type-var? t0) (type? t0)))
            (assert (or (type-var? t1) (type? t1)))
            (assert (hash-map? state))
            todo))]))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (type-hash r)))

  (record-type-hash-procedure (record-type-descriptor type-var)
    (lambda (r #:hash) (equal-hash (cons '#:type-var (force (type-var-identifier r))))))
  
  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (= (type-hash a) (type-hash b)))))
