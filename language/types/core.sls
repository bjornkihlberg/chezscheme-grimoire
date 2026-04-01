#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (dbg))

  (export type?
          type-hash)

  (define-record-type type
    [fields hash]
    [protocol (lambda (new)
                (lambda (hash)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (number? hash))
                                (assert (exact? hash))
                                (assert (positive? hash))])
                  (new hash)))])

  (export make-type-var
          type-var?
          type-var-identifier)

  (define-record-type type-var
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(fx= (debug-level) 3) (assert (symbol? identifier))])
                  (new identifier)))])

  (export make-any-type
          any-type?)

  (define-record-type any-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:any-type))))])

  (export make-empty-type
          empty-type?)

  (define-record-type empty-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:empty-type))))])

  (export type-union
          one-of?
          one-of-types)

  (define (type-union . types)
    todo)

  (define-record-type one-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(fx= (debug-level) 3)
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  todo))])

  (export type-intersection
          all-of?
          all-of-types)

  (define (type-intersection . types)
    todo)

  (define-record-type all-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(fx= (debug-level) 3)
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  todo))])

  (export make-alias-type
          alias-type?
          alias-type-head
          alias-type-body)

  (define-record-type alias-type
    [parent type]
    [fields head body]
    [protocol (lambda (new)
                (lambda (head body)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (type? head))
                                (assert (procedure? body))
                                (assert (logbit? 1 (procedure-arity-mask body)))])
                  todo))])

  (export make-nominal-type
          nominal-type?
          nominal-type-identifier
          nominal-type-upper-parameters
          nominal-type-lower-parameters)

  (define-record-type nominal-type
    [parent type]
    [fields identifier upper-parameters lower-parameters]
    [protocol (lambda (new)
                (lambda (identifier upper-parameters lower-parameters)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (symbol? identifier))
                                (let loop ([upper-parameters upper-parameters])
                                  (cond [(pair? upper-parameters)
                                          (assert (or (type-var? (car upper-parameters)) (type? (car upper-parameters))))
                                          (loop (cdr upper-parameters))]
                                        [(null? upper-parameters)]
                                        [else (assert (or (type-var? upper-parameters) (type? upper-parameters)))]))
                                (let loop ([lower-parameters lower-parameters])
                                  (cond [(pair? lower-parameters)
                                          (assert (or (type-var? (car lower-parameters)) (type? (car lower-parameters))))
                                          (loop (cdr lower-parameters))]
                                        [(null? lower-parameters)]
                                        [else (assert (or (type-var? lower-parameters) (type? lower-parameters)))]))])
                  ((new (equal-hash (list identifier upper-parameters lower-parameters)))
                    identifier
                    upper-parameters
                    lower-parameters)))])

  (export make-state
          state?
          state-constraints)

  (define-record-type state
    [fields constraints]
    [protocol (lambda (new)
                (case-lambda
                  [() (new hash-map-empty)]
                  [(t0 t1 state)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (state? state))
                                  (cond [(type? t0) (assert (type-var? t1))]
                                        [(type? t1) (assert (type-var? t0))]
                                        [else (assert (and (type-var? t0) (type-var? t1)))])])
                    todo]))])

  (export solve)

  (define (solve state)
    (meta-cond [(zero? (optimize-level)) (assert (state? state))])
    todo)

  (export type>=)

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (make-state))]
      [(t0 t1 state)
        (meta-cond [(zero? (optimize-level))
                      (unless (or (type-var? t0) (type? t0)) (assertion-violationf 'type>= "expected (or (type-var? t0) (type? t0)) but got ~s" t0))
                      (unless (or (type-var? t1) (type? t1)) (assertion-violationf 'type>= "expected (or (type-var? t1) (type? t1)) but got ~s" t1))
                      (unless (state? state) (assertion-violationf 'type>= "expected (state? state) but got ~s" state))])
        (let type>= ([t0 t0] [t1 t1] [internal-type-vars (hash-set)] [state state])
          (meta-cond [(fx= (debug-level) 3)
                        (assert (or (type-var? t0) (type? t0)))
                        (assert (or (type-var? t1) (type? t1)))
                        (assert (state? state))])
          (cond [(and (nominal-type? t0) (nominal-type? t1))
                  (if (symbol=? (nominal-type-identifier t0)
                                (nominal-type-identifier t1))
                      (let loop  ([t0-uppers (nominal-type-upper-parameters t0)]
                                  [t1-uppers (nominal-type-upper-parameters t1)])
                        (cond [(and (null? t0-uppers) (null? t1-uppers))
                                state]
                              [(and (pair? t0-uppers) (pair? t1-uppers))
                                todo]
                              [(type? t0-uppers) todo]
                              [(type? t1-uppers) todo]
                              [else todo]))
                      todo)]

                [else todo]))]))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (type-hash r)))

  (record-type-hash-procedure (record-type-descriptor type-var)
    (lambda (r #:hash) (symbol-hash (type-var-identifier r))))

  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (= (type-hash a) (type-hash b)))))
