#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (only (utilities) option ~~> ~>)
          (dbg))

  (export type?)

  (define (type? t)
    (or (type-var? t)
        (debruijn-type? t)
        (value-type? t)
        (any-type? t)
        (empty-type? t)
        (one-of-type? t)
        (nominal-type? t)
        (procedure-type? t)
        (case-procedure-type? t)
        (quantified-type? t)))

  (export make-type-var
          type-var?
          type-var-identifier)

  (define-record-type type-var
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(fx= (debug-level) 3) (assert (symbol? identifier))])
                  (new identifier)))])

  (export make-value-type
          value-type?)

  (define-record-type value-type
    [fields value]
    [protocol (lambda (new)
                (lambda (value)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (or (symbol? value)
                                            (number? value)
                                            (string? value)
                                            (char? value)
                                            (boolean? value)
                                            (fxvector? value)
                                            (flvector? value)
                                            (bytevector? value)
                                            (null? value)))])
                  (new value)))])

  (export make-any-type
          any-type?)

  (define-record-type any-type)

  (export make-empty-type
          empty-type?)

  (define-record-type empty-type)

  (define (type-intersection type . types)
    (apply list type types))

  (export type-union
          make-one-of-type
          one-of-type?
          one-of-type-value-type-alternatives
          one-of-type-procedure-type-alternatives
          one-of-type-nominal-type-alternatives)

  (define type-union
    (case-lambda
      [() todo]
      [(type) todo]
      [types todo]))

  ; OPTIMIZE normalize nominals on their refinements
  ; OPTIMIZE normalize nominals and procedure types on their parameters

  (define-record-type one-of-type
    [fields value-type-alternatives procedure-type-alternatives nominal-type-alternatives]
    [protocol (lambda (new)
                (lambda (value-type-alternatives procedure-type-alternatives nominal-type-alternatives)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (hash-set? value-type-alternatives))
                                (hash-set-for-each value-type-alternatives
                                  (lambda (value-type-alternative)
                                    (assert (value-type? value-type-alternative))))
                                (assert (hash-map? procedure-type-alternatives))
                                (hash-map-for-each procedure-type-alternatives
                                  (rec loop
                                    (lambda (arity-mask procedure-type-alternative)
                                      (if (quantified-type? procedure-type-alternative)
                                          (loop arity-mask (quantified-type-expression/variables procedure-type-alternative))
                                          (begin
                                            (assert (fixnum? arity-mask))
                                            (assert (or (procedure-type? procedure-type-alternative)
                                                        (case-procedure-type? procedure-type-alternative)))
                                            (cond [(procedure-type? procedure-type-alternative)
                                                    (assert (= arity-mask (procedure-type-arity-mask procedure-type-alternative)))]
                                                  [(case-procedure-type? procedure-type-alternative)
                                                    (assert (= arity-mask (case-procedure-type-arity-mask procedure-type-alternative)))]))))))
                                (assert (hash-map? nominal-type-alternatives))
                                (hash-map-for-each nominal-type-alternatives
                                  (lambda (identifier nominal-type-alternatives)
                                    (assert (symbol? identifier))
                                    (assert (hash-set? nominal-type-alternatives))
                                    (hash-set-for-each nominal-type-alternatives
                                      (lambda (nominal-type-alternative)
                                        (let ([nominal-type-alternative (if (quantified-type? nominal-type-alternative)
                                                                            (quantified-type-expression/variables nominal-type-alternative)
                                                                            nominal-type-alternative)])
                                          (assert (nominal-type? nominal-type-alternative))
                                          (assert (symbol=? identifier (nominal-type-identifier nominal-type-alternative))))))))
                                (assert (fx>= (fx+  (hash-set-size value-type-alternatives)
                                                    (hash-map-size procedure-type-alternatives)
                                                    (hash-map-size nominal-type-alternatives))
                                              2))])
                  (new value-type-alternatives procedure-type-alternatives nominal-type-alternatives)))])

  (export make-type-refinement
          type-refinement?
          type-refinement-identifier
          type-refinement-parameter
          type-refinement-predicate)

  ; TODO look into associating predicate with symbol prop for identifier

  (define-record-type type-refinement
    [fields identifier parameter predicate]
    [protocol (lambda (new)
                (lambda (identifier parameter predicate)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (symbol? identifier))
                                (when predicate
                                  (assert (procedure? predicate))
                                  (assert (logbit? 1 (procedure-arity-mask predicate))))])
                  (new identifier parameter predicate)))])

  (export make-nominal-type
          nominal-type?
          nominal-type-identifier
          nominal-type-upper-parameters
          nominal-type-lower-parameters
          nominal-type-alias-constructor
          nominal-type-refinements)

  ; TODO look into associating alias-constructor with symbol prop for identifier

  (define-record-type nominal-type
    [fields identifier upper-parameters lower-parameters alias-constructor refinements]
    [protocol (lambda (new)
                (lambda (identifier upper-parameters lower-parameters alias-constructor refinements)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (symbol? identifier))
                                (assert (list? upper-parameters))
                                (for-each (lambda (upper-parameter) (assert (type? upper-parameter)))
                                          upper-parameters)
                                (assert (list? lower-parameters))
                                (for-each (lambda (lower-parameter) (assert (type? lower-parameter)))
                                          lower-parameters)
                                (when alias-constructor (assert (procedure? alias-constructor)))
                                (when refinements
                                  (assert (hash-set? refinements))
                                  (assert (fxpositive? (hash-set-size refinements)))
                                  (hash-set-for-each refinements
                                    (lambda (refinement) (assert (type-refinement? refinement)))))
                                (cond [(and alias-constructor refinements)
                                        (assert (logbit? 1 (procedure-arity-mask alias-constructor)))
                                        (assert (not (logbit? 0 (procedure-arity-mask alias-constructor))))]
                                      [alias-constructor
                                        (assert (not refinements))
                                        (when (logbit? 0 (procedure-arity-mask alias-constructor))
                                          (assert (not (logbit? 1 (procedure-arity-mask alias-constructor)))))
                                        (when (logbit? 1 (procedure-arity-mask alias-constructor))
                                          (assert (not (logbit? 0 (procedure-arity-mask alias-constructor)))))]
                                      [refinements
                                        (assert (not alias-constructor))
                                        (hash-set-for-each refinements
                                          (lambda (refinement)
                                            (assert (not (type-refinement-predicate refinement)))))])])
                  (new identifier upper-parameters lower-parameters alias-constructor refinements)))])

  (export make-procedure-type
          procedure-type?
          procedure-type-arity-mask
          procedure-type-parameter-types
          procedure-type-rest-type
          procedure-type-return-type)

  (define-record-type procedure-type
    [fields arity-mask parameter-types rest-type return-type]
    [protocol (lambda (new)
                (lambda (parameter-types rest-type return-type)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? parameter-types))
                                (for-each (lambda (parameter-type) (assert (type? parameter-type)))
                                          parameter-types)
                                (assert (or (not rest-type) (type? rest-type)))
                                (assert (type? return-type))])
                  (new
                    (fx* (if rest-type -1 1) (fxarithmetic-shift-left 1 (length parameter-types)))
                    parameter-types
                    rest-type
                    return-type)))])

  (export make-case-procedure-type
          case-procedure-type?
          case-procedure-type-cases)

  (define-record-type case-procedure-type
    [fields arity-mask cases]
    [protocol (lambda (new)
                (lambda (cases)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? cases))
                                (assert (fx>= (length cases) 2))
                                (let ([cases (map (~~> (if (quantified-type? <>) (quantified-type-expression/debruijns <>) <>)) cases)])
                                  (define xs cases)
                                  (for-each (lambda (t) (assert (procedure-type? t)))
                                            cases)
                                  (let loop  ([cases (cdr cases)]
                                              [n (length (procedure-type-parameter-types (car cases)))])
                                    (unless (null? cases)
                                      (let ([m (length (procedure-type-parameter-types (car cases)))])
                                        (if (null? (cdr cases))
                                            (unless (procedure-type-rest-type (car cases))
                                              (assert (fx> m n)))
                                            (begin
                                              (assert (not (procedure-type-rest-type (car cases))))
                                              (assert (fx> m n))
                                              (loop (cdr cases) m)))))))])
                  (new
                    (fold-left
                      (lambda (acc procedure-type)
                        (fxior acc
                          (procedure-type-arity-mask
                            (if (quantified-type? procedure-type)
                                (quantified-type-expression/debruijns procedure-type)
                                procedure-type))))
                      0 cases)
                    cases)))])

  (export make-quantified-type
          quantified-type?
          quantified-type-quantification
          quantified-type-constructor
          quantified-type-expression/nominals
          quantified-type-expression/variables)

  (define (quantified-type-expression/nominals quantified-type)
    (meta-cond [(fxzero? (optimize-level)) (assert (quantified-type? quantified-type))])
    (apply
      (quantified-type-constructor quantified-type)
      (~> (quantified-type-constructor quantified-type)
          (procedure-arity-mask <>)
          (fxfirst-bit-set <>)
          (iota <>)
          (map (~~> (make-nominal-type (gensym "nom") '() '() #f #f)) <>))))

  (define (quantified-type-expression/variables quantified-type)
    (meta-cond [(fxzero? (optimize-level)) (assert (quantified-type? quantified-type))])
    (apply
      (quantified-type-constructor quantified-type)
      (~> (quantified-type-constructor quantified-type)
          (procedure-arity-mask <>)
          (fxfirst-bit-set <>)
          (iota <>)
          (map (~~> (make-type-var (gensym "var"))) <>))))

  (define quantified-depth
    (make-parameter 0
      (lambda (quantified-depth)
        (assert (fixnum? quantified-depth))
        quantified-depth)))

  (export quantified-type-expression/debruijns)

  (define (quantified-type-expression/debruijns quantified-type)
    (meta-cond [(fx= (debug-level) 3) (assert (quantified-type? quantified-type))])
    (let ([ix (box 0)] [depth (quantified-depth)])
      (parameterize ([quantified-depth (fx1+ (quantified-depth))])
        (apply
          (quantified-type-constructor quantified-type)
          (~> (quantified-type-constructor quantified-type)
              (procedure-arity-mask <>)
              (fxfirst-bit-set <>)
              (iota <>)
              (map (~~> (make-debruijn-type depth (delay (let ([i (unbox ix)]) (set-box! ix (fx1+ i)) i)))) <>))))))

  (define-record-type debruijn-type
    [fields depth get-index]
    [protocol (lambda (new)
                (lambda (depth get-index)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (fixnum? depth))
                                (assert (procedure? get-index))
                                (assert (logbit? 0 (procedure-arity-mask get-index)))])
                  (new depth get-index)))])

  (define-record-type quantified-type
    [fields quantification constructor]
    [protocol (lambda (new)
                (lambda (quantification constructor)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (memq quantification '(for-all exists)))
                                (assert (procedure? constructor))
                                (assert (fxpositive? (procedure-arity-mask constructor)))
                                (let ([arity (fxfirst-bit-set (procedure-arity-mask constructor))])
                                  (assert (fxpositive? arity))
                                  (let ([type (apply constructor (map (~~> (make-type-var (gensym))) (iota arity)))])
                                    (assert (or (procedure-type? type)
                                                (nominal-type? type)))))])
                  (new quantification constructor)))])

  (export state?)

  (define-record-type state
    [fields lts gts]
    [protocol (lambda (new)
                (case-lambda
                  [() (new '() '())]
                  [(lts gts)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (list? lts))
                                  (for-each (lambda (k/v)
                                              (assert (pair? k/v))
                                              (assert (type-var? (car k/v)))
                                              (assert (type? (cdr k/v))))
                                            lts)
                                  (assert (list? gts))
                                  (for-each (lambda (k/v)
                                              (assert (pair? k/v))
                                              (assert (type-var? (car k/v)))
                                              (assert (type? (cdr k/v))))
                                            gts)])
                    (new lts gts)]))])

  (define (extend-state-lts x t state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (state? state))
                  (assert (type-var? x))
                  (assert (type? t))])
    todo)

  (define (extend-state-gts x t state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (state? state))
                  (assert (type-var? x))
                  (assert (type? t))])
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
        (let type>= ([t0 t0] [t1 t1] [state state])
          (meta-cond [(fx= (debug-level) 3)
                        (assert (type? t0))
                        (assert (type? t1))
                        (assert (state? state))])
          (cond [(eq? t0 t1) state]
                [(any-type? t0) state]
                [(empty-type? t1) state]
                [(value-type? t0) (and (equal? t0 t1) state)]
                [(and (nominal-type? t0) (nominal-type? t1))
                  (and (eq? (nominal-type-identifier t0) (nominal-type-identifier t1))
                    todo)]
                [(one-of-type? t0)
                  (cond [(one-of-type? t1) todo]
                        [else todo])]
                [else (dbg (values t0 t1)) todo]))]))

  (record-type-hash-procedure (record-type-descriptor value-type)
    (lambda (r hash) (hash (value-type-value r))))

  (record-type-hash-procedure (record-type-descriptor type-refinement)
    (lambda (r hash) (hash (list (type-refinement-identifier r) (type-refinement-parameter r)))))

  (record-type-hash-procedure (record-type-descriptor debruijn-type)
    (lambda (r hash) (hash (list (force (debruijn-type-get-index r)) (fx- (debruijn-type-depth r) (quantified-depth))))))

  (record-type-hash-procedure (record-type-descriptor quantified-type)
    (lambda (r hash) (hash (list (quantified-type-quantification r) (quantified-type-expression/debruijns r)))))

  (record-type-hash-procedure (record-type-descriptor any-type)
    (lambda (#:r #:hash) (symbol-hash '#:any-type)))

  (record-type-hash-procedure (record-type-descriptor empty-type)
    (lambda (#:r #:hash) (symbol-hash '#:empty-type)))

  (record-type-hash-procedure (record-type-descriptor one-of-type)
    (lambda (r hash) (hash (list  (one-of-type-value-type-alternatives r)
                                  (one-of-type-procedure-type-alternatives r)
                                  (one-of-type-nominal-type-alternatives r)))))

  (record-type-hash-procedure (record-type-descriptor nominal-type)
    (lambda (r hash) (hash (list  (nominal-type-identifier r)
                                  (nominal-type-upper-parameters r)
                                  (nominal-type-lower-parameters r)
                                  (nominal-type-refinements r)))))

  (record-type-hash-procedure (record-type-descriptor procedure-type)
    (lambda (r hash) (hash (list  (procedure-type-parameter-types r)
                                  (procedure-type-rest-type r)
                                  (procedure-type-return-type r)))))

  (record-type-hash-procedure (record-type-descriptor case-procedure-type)
    (lambda (r hash) (hash (case-procedure-type-cases r))))

  (record-type-equal-procedure (record-type-descriptor debruijn-type)
    (lambda (a b e?) (and (e? (force (debruijn-type-get-index a)) (force (debruijn-type-get-index b)))
                          (e? (debruijn-type-depth a) (debruijn-type-depth b)))))

  (record-type-equal-procedure (record-type-descriptor type-var)
    (lambda (a b e?) (e? (type-var-identifier a) (type-var-identifier b))))

  (record-type-equal-procedure (record-type-descriptor value-type)
    (lambda (a b e?) (e? (value-type-value a) (value-type-value b))))

  (record-type-equal-procedure (record-type-descriptor procedure-type)
    (lambda (a b e?) (and (=  (procedure-type-arity-mask a)
                              (procedure-type-arity-mask b))
                          (e? (procedure-type-parameter-types a)
                              (procedure-type-parameter-types b))
                          (e? (procedure-type-rest-type a)
                              (procedure-type-rest-type b))
                          (e? (procedure-type-return-type a)
                              (procedure-type-return-type b)))))

  (record-type-equal-procedure (record-type-descriptor case-procedure-type)
    (lambda (a b e?) (and (=  (case-procedure-type-arity-mask a)
                              (case-procedure-type-arity-mask b))
                          (e? (case-procedure-type-cases a)
                              (case-procedure-type-cases b)))))

  (record-type-equal-procedure (record-type-descriptor type-refinement)
    (lambda (a b e?) (and (e? (type-refinement-identifier a) (type-refinement-identifier b))
                          (e? (type-refinement-parameter a) (type-refinement-parameter b)))))

  (record-type-equal-procedure (record-type-descriptor quantified-type)
    (lambda (a b e?) (and (e? (quantified-type-quantification a)
                              (quantified-type-quantification b))
                          (e? (quantified-type-expression/debruijns a)
                              (quantified-type-expression/debruijns b)))))

  (record-type-equal-procedure (record-type-descriptor nominal-type)
    (lambda (a b e?) (and (e? (nominal-type-identifier a) (nominal-type-identifier b))
                          (e? (nominal-type-upper-parameters a)
                              (nominal-type-upper-parameters b))
                          (e? (nominal-type-lower-parameters a)
                              (nominal-type-lower-parameters b))
                          (e? (nominal-type-refinements a)
                              (nominal-type-refinements b)))))

  (record-type-equal-procedure (record-type-descriptor one-of-type)
    (lambda (a b e?) (and (e? (one-of-type-value-type-alternatives a) (one-of-type-value-type-alternatives b))
                          (e? (one-of-type-procedure-type-alternatives a) (one-of-type-procedure-type-alternatives b))
                          (e? (one-of-type-nominal-type-alternatives a) (one-of-type-nominal-type-alternatives b)))))

  (record-writer (record-type-descriptor debruijn-type)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[debruijn-type ")
      (wr (fx- (debruijn-type-depth r) (quantified-depth)) textual-output-port)
      (put-char textual-output-port #\:)
      (wr (force (debruijn-type-get-index r)) textual-output-port)
      (put-char textual-output-port #\]))))
