#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (dbg))

  (export type?
          type-hash
          type-ground?)

  (define-record-type type
    [fields hash ground?]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(hash) (make hash #t)]
                    [(hash ground?)
                      (meta-cond [(fx= (debug-level) 3)
                                    (assert (number? hash))
                                    (assert (exact? hash))
                                    (assert (positive? hash))
                                    (assert (boolean? ground?))])
                      (new hash ground?)])))])

  (define-record-type type-var
    [fields identifier hash]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(fx= (debug-level) 3) (assert (symbol? identifier))])
                  (new identifier)))])

  (define (ground? type)
    (meta-cond [(fx= (debug-level) 3) (assert (or (type-var? type) (type? type)))])
    (and (type? type) (type-ground? type)))

  (define-record-type any-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:any-type) #t)))])

  (define-record-type empty-type
    [parent type]
    [protocol (lambda (new) (lambda () (new (symbol-hash '#:empty-type) #t)))])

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

  (define-record-type one-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(fx= (debug-level) 3)
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  todo))])

  (define-record-type all-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda types
                  (meta-cond [(fx= (debug-level) 3)
                                (for-each (lambda (type) (assert (or (type-var? type) (type? type))))
                                          types)])
                  todo))])

  (define-record-type structured-type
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
                  todo))])

  (define-record-type refinement-type
    [parent type]
    [fields base parameters]
    [protocol (lambda (new)
                (lambda (base parameters)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (type? base))
                                (assert (hash-map? parameters))])
                  todo))])

  (define (dnf type)
    (meta-cond [(zero? (optimize-level)) (assert (type? type))])
    todo)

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

  (define (check-constraints state)
    (meta-cond [(zero? (optimize-level)) (assert (state? state))])
    todo)

  (define :>
    (case-lambda
      [(t0 t1) (:> t0 t1 (make-state))]
      [(t0 t1 state)
        (meta-cond [(zero? (optimize-level))
                      (unless (or (type-var? t0) (type? t0)) (assertion-violationf ':> "expected (or (type-var? t0) (type? t0)) but got ~s" t0))
                      (unless (or (type-var? t1) (type? t1)) (assertion-violationf ':> "expected (or (type-var? t1) (type? t1)) but got ~s" t1))
                      (unless (state? state) (assertion-violationf ':> "expected (state? state) but got ~s" state))])
        (let :> ([t0 t0] [t1 t1] [internal-type-vars (hash-set)] [state state])
          (meta-cond [(fx= (debug-level) 3)
                        (assert (or (type-var? t0) (type? t0)))
                        (assert (or (type-var? t1) (type? t1)))
                        (assert (state? state))])
          todo)]))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (type-hash r)))

  (record-type-hash-procedure (record-type-descriptor type-var)
    (lambda (r #:hash) (equal-hash (cons '#:type-var (force (type-var-identifier r))))))
  
  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (= (type-hash a) (type-hash b)))))
