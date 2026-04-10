#!chezscheme

(library (logic types)
  (export)

  (import (chezscheme)
          (stream)
          (hash-set)
          (propagator)
          (only (utilities) ~~>)
          (dbg))

  (export type?
          (rename [upper-ungroundedness type-upper-ungroundedness]
                  [lower-ungroundedness type-lower-ungroundedness]))

  (define-record-type type
    [fields hash upper-ungroundedness lower-ungroundedness])

  (export type-variable?
          make-type-variable
          type-variable-identifier)

  (define-record-type type-variable
    [parent type]
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(zero? (optimize-level))
                                (unless (or (symbol? identifier) (fixnum? identifier))
                                  (assertion-violationf 'make-type-variable
                                    "expected (or (symbol? identifier) (fixnum? identifier)) but got ~s"
                                    identifier))])
                  ((new (equal-hash identifier) '() '()) identifier)))])

  (define (upper-ungroundedness type)
    (if (type-variable? type) (list type) (type-upper-ungroundedness type)))

  (define (lower-ungroundedness type)
    (if (type-variable? type) '() (type-lower-ungroundedness type)))

  (export intersection-of?
          make-intersection-of
          intersection-of-types)

  (define-record-type intersection-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda (types)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (hash-set? types))
                                (hash-set-for-each types (~~> (assert (type? <>))))])
                  (let loop ([upper-ug '()] [lower-ug '()] [ts (hash-set->list types)])
                    (if (null? ts)
                        ((new
                          (equal-hash types)
                          upper-ug
                          lower-ug)
                          types)
                        (loop (append (upper-ungroundedness (car ts)) upper-ug)
                              (append (lower-ungroundedness (car ts)) lower-ug)
                              (cdr ts))))))])

  (export union-of?
          make-union-of
          union-of-types)

  (define-record-type union-of
    [parent type]
    [fields types]
    [protocol (lambda (new)
                (lambda (types)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (hash-set? types))
                                (hash-set-for-each types (~~> (assert (type? <>))))])
                  (let loop ([upper-ug '()] [lower-ug '()] [ts (hash-set->list types)])
                    (if (null? ts)
                        ((new
                          (equal-hash types)
                          upper-ug
                          lower-ug)
                          types)
                        (loop (append (upper-ungroundedness (car ts)) upper-ug)
                              (append (lower-ungroundedness (car ts)) lower-ug)
                              (cdr ts))))))])

  (export nominal-type?
          make-nominal-type
          nominal-type-identifier
          nominal-type-upper-parameters
          nominal-type-lower-parameters
          nominal-type-upper-rest-parameter
          nominal-type-lower-rest-parameter)

  (define-record-type nominal-type
    [parent type]
    [fields identifier
            upper-parameters
            lower-parameters
            upper-rest-parameter
            lower-rest-parameter]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(identifier) (make identifier '() '())]
                    [(identifier upper-parameters lower-parameters) (make identifier upper-parameters lower-parameters #f #f)]
                    [(identifier upper-parameters lower-parameters upper-rest-parameter lower-rest-parameter)
                      (meta-cond [(fx= (debug-level) 3)
                                    (assert (symbol? identifier))
                                    (assert (list? upper-parameters))
                                    (for-each (~~> (assert (type? <>))) upper-parameters)
                                    (assert (list? lower-parameters))
                                    (for-each (~~> (assert (type? <>))) lower-parameters)
                                    (assert (or (not upper-rest-parameter) (type? upper-rest-parameter)))
                                    (assert (or (not lower-rest-parameter) (type? lower-rest-parameter)))])
                      ((new (equal-hash (vector identifier upper-parameters lower-parameters upper-rest-parameter lower-rest-parameter))
                            (fold-left
                              (lambda (acc upper-parameter)
                                (if (type-variable? upper-parameter)
                                    (if (member upper-parameter acc) acc (cons upper-parameter acc))
                                    (fold-left
                                      (lambda (acc t)
                                        (meta-cond [(fx= (debug-level) 3) (assert (type-variable? t))])
                                        (if (member t acc) acc (cons t acc)))
                                      acc
                                      (type-upper-ungroundedness upper-parameter))))
                              (cond [(not upper-rest-parameter) '()]
                                    [(type-variable? upper-rest-parameter) (list upper-rest-parameter)]
                                    [else (meta-cond [(fx= (debug-level) 3) (assert (type? upper-rest-parameter))])
                                          (type-upper-ungroundedness upper-rest-parameter)])
                              upper-parameters)
                            (fold-left
                              (lambda (acc lower-parameter)
                                (if (type-variable? lower-parameter)
                                    (if (member lower-parameter acc) acc (cons lower-parameter acc))
                                    (fold-left
                                      (lambda (acc t)
                                        (meta-cond [(fx= (debug-level) 3) (assert (type-variable? t))])
                                        (if (member t acc) acc (cons t acc)))
                                      acc
                                      (type-lower-ungroundedness lower-parameter))))
                              (cond [(not lower-rest-parameter) '()]
                                    [(type-variable? lower-rest-parameter) (list lower-rest-parameter)]
                                    [else (meta-cond [(fx= (debug-level) 3) (assert (type? lower-rest-parameter))])
                                          (type-lower-ungroundedness lower-rest-parameter)])
                              lower-parameters))
                          identifier
                          upper-parameters
                          lower-parameters
                          upper-rest-parameter
                          lower-rest-parameter)])))])

  (define temporary-identifiers
    (let loop ([i 0])
      (stream-cons* (gensym (format #f "t-~s" i))
                    (loop (fx1+ i)))))

  (export quantified-type?
          make-quantified-type
          quantified-type-constructor)

  (define-record-type quantified-type
    [parent type]
    [fields direction constructor]
    [protocol (lambda (new)
                (lambda (direction constructor)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (memq direction '(for-all exists)))
                                (assert (procedure? constructor))
                                (assert (fxpositive? (procedure-arity-mask constructor)))
                                (assert (fx= 1 (fxbit-count (procedure-arity-mask constructor))))])
                  (let*  ([arity (fxfirst-bit-set (procedure-arity-mask constructor))]
                          [args (stream->list (stream-take arity (stream-map make-nominal-type temporary-identifiers)))]
                          [type (apply constructor args)])
                    (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                    ((new
                      (equal-hash type)
                      (upper-ungroundedness type)
                      (lower-ungroundedness type))
                      direction
                      constructor))))])

  (export type>=-o)

  (define (type>=-o t0 t1)
    todo)

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (type-hash r)))

  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (= (equal-hash a) (equal-hash b)))))
