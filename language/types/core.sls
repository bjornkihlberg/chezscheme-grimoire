#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (only (utilities) option ~~>)
          (dbg))

  (export type?)

  (define-record-type type
    [fields gen-hash]
    [protocol (lambda (new)
                (lambda (gen-hash)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (procedure? gen-hash))
                                (assert (logbit? 0 (procedure-arity-mask gen-hash)))])
                  (new gen-hash)))])

  (export make-type-var
          type-var?
          type-var-identifier)

  (define-record-type type-var
    [parent type]
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(fx= (debug-level) 3) (assert (symbol? identifier))])
                  ((new (delay (symbol-hash identifier))) identifier)))])

  (export make-any-type
          any-type?)

  (define-record-type any-type
    [parent type]
    [protocol (lambda (new)
                (lambda ()
                  ((new (delay (symbol-hash '#:any-type))))))])

  (export type-intersection)

  (define (type-intersection . types)
    todo)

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
                                (for-each (lambda (type) (assert (type? type)))
                                          types)])
                  (let ([types (apply hash-set types)])
                    ((new (delay (equal-hash types))) types))))])

  (export make-alias-type
          alias-type?
          alias-type-head
          alias-type-constructor)

  (define-record-type alias-type
    [parent type]
    [fields head constructor]
    [protocol (lambda (new)
                (lambda (head constructor)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (nominal-type? head))
                                (assert (procedure? constructor))
                                (assert (logbit? 0 (procedure-arity-mask constructor)))
                                (assert (type? (constructor)))])
                  ((new (type-gen-hash head)) head constructor)))])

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
                                (assert (list? upper-parameters))
                                (for-each (lambda (upper-parameter) (assert (type? upper-parameter)))
                                          upper-parameters)
                                (assert (list? lower-parameters))
                                (for-each (lambda (lower-parameter) (assert (type? lower-parameter)))
                                          lower-parameters)])
                  ((new (delay (equal-hash (list '#:nominal-type identifier upper-parameters lower-parameters))))
                    identifier
                    upper-parameters
                    lower-parameters)))])

  (export make-refinement-type
          refinement-type?
          refinement-type-base
          refinement-type-refinements)

  (define-record-type refinement-type
    [parent type]
    [fields base refinements]
    [protocol (lambda (new)
                (lambda (base refinements)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (type? base))
                                (assert (hash-set? refinements))])
                  ((new (delay (equal-hash (list '#:refinement-type base refinements))))
                    base
                    refinements)))])

  (export make-procedure-type
          procedure-type?
          procedure-type-parameter-types
          procedure-type-return-type)

  (define-record-type procedure-type
    [parent type]
    [fields parameter-types return-type]
    [protocol (lambda (new)
                (lambda (parameter-types return-type)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? parameter-types))
                                (for-each (lambda (parameter-type) (assert (type? parameter-types)))
                                          parameter-types)
                                (assert (type? return-type))])
                  ((new (delay (equal-hash (list '#:procedure-type parameter-types return-type))))
                    parameter-types
                    return-type)))])

  (define quantified-type-depth
    (make-parameter 0
      (lambda (quantified-type-depth)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (fixnum? quantified-type-depth))
                      (assert (fxnonnegative? quantified-type-depth))])
        quantified-type-depth)))

  (define-record-type debruijn
    [parent type]
    [protocol (lambda (new)
                (lambda (gen-index depth)
                  ((new (lambda () (equal-hash (list '#:debruijn (dbg (force gen-index)) (fx- (quantified-type-depth) depth))))))))])

  (export make-quantified-type
          quantified-type?
          quantified-type-qauntification
          quantified-type-constructor)

  (define-record-type quantified-type
    [parent type]
    [fields qauntification constructor]
    [protocol (lambda (new)
                (lambda (qauntification constructor)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (memq qauntification '(for-all exists)))
                                (assert (procedure? constructor))
                                (assert (fxpositive? (procedure-arity-mask constructor)))])
                  (let ([arity (fxfirst-bit-set (procedure-arity-mask constructor))]
                        [depth (quantified-type-depth)]
                        [i 0])
                    (assert (fxpositive? arity))
                    (let ([debruijns (map (~~> (make-debruijn (delay (let ([ix i]) (set! i (fx1+ ix)) ix)) depth)) (iota arity))])
                      (let ([body (parameterize ([quantified-type-depth (fx1+ depth)]) (apply constructor debruijns))])
                        (assert (type? body))
                        ((new (type-gen-hash body))
                          qauntification
                          constructor))))))])

  (export make-state
          state?)

  (define-record-type state
    [fields lts gts]
    [protocol (lambda (new)
                (case-lambda
                  [() (new (hash-map) (hash-map))]
                  [(lts gts)
                    (meta-cond [(zero? (optimize-level))
                                  (assert (hash-map? lts))
                                  (assert (hash-map? gts))])
                    (meta-cond [(fx= (debug-level) 3)
                                  (hash-map-for-each lts
                                    (lambda (k v) (assert (type-var? k))
                                                  (assert (type? v))))
                                  (hash-map-for-each gts
                                    (lambda (k v) (assert (type-var? k))
                                                  (assert (type? v))))])
                    (new lts gts)]))])

  (define (extend-state rel x t state)
    (meta-cond [(zero? (optimize-level))
                  (assert (memq rel '(:> <:)))
                  (assert (state? state))
                  (assert (type-var? x))
                  (assert (type? t))])
    todo)

  (export inferred-type)

  (define (inferred-type t state)
    (meta-cond [(zero? (optimize-level))
                  (assert (type? t))
                  (assert (state? state))])
    todo)

  (export type>=)

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (make-state))]
      [(t0 t1 state)
        (meta-cond [(zero? (optimize-level))
                      (assert (type? t0))
                      (assert (type? t1))
                      (assert (state? state))])
        (let type>= ([t0 t0] [t1 t1] [internal-type-vars (hash-set)] [state state])
          (meta-cond [(fx= (debug-level) 3)
                        (assert (type? t0))
                        (assert (type? t1))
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
                              [else todo]))
                      todo)]

                [else todo]))]))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (force (type-gen-hash r)))))
