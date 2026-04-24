#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (only (utilities) option ~~>)
          (dbg))

  (export type?)

  (define (type? t)
    (or (type-var? t)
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
          one-of-type?
          one-of-type-alternatives)

  (define type-union
    (case-lambda
      [() todo]
      [(type) todo]
      [types todo]))

  (define-record-type one-of-type
    [fields alternatives]
    [protocol (lambda (new)
                (lambda (alternatives)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? alternatives))
                                (assert (fx>= (length alternatives) 2))
                                (for-each (lambda (alternative)
                                            (assert (or (value-type? alternative)
                                                        (nominal-type? alternative)
                                                        (procedure-type? alternative)
                                                        (case-procedure-type? alternative)
                                                        (quantified-type? alternative))))
                                          alternatives)
                                (let loop ([alternatives alternatives])
                                  (unless (null? alternatives)
                                    (for-each (lambda (alternative) (assert (not (equal? alternative (car alternatives)))))
                                              (cdr alternatives))
                                    (cond [(procedure-type? (car alternatives))
                                            (let ([mask0 (procedure-type-arity-mask (car alternatives))])
                                              (for-each (lambda (alternative)
                                                          (cond [(procedure-type? alternative)
                                                                  (assert (not (= mask0 (procedure-type-arity-mask alternative))))]
                                                                [(case-procedure-type? alternative)
                                                                  (assert (not (= mask0 (case-procedure-type-arity-mask alternative))))]))
                                                        (cdr alternatives)))]
                                          [(case-procedure-type? (car alternatives))
                                            (let ([mask0 (case-procedure-type-arity-mask (car alternatives))])
                                              (for-each (lambda (alternative)
                                                          (cond [(procedure-type? alternative)
                                                                  (assert (not (= mask0 (procedure-type-arity-mask alternative))))]
                                                                [(case-procedure-type? alternative)
                                                                  (assert (not (= mask0 (case-procedure-type-arity-mask alternative))))]))
                                                        (cdr alternatives)))]
                                          [(quantified-type? (car alternatives))
                                            todo]
                                          [(value-type? (car alternatives))
                                            todo]
                                          [(nominal-type? (car alternatives))
                                            todo])
                                    (loop (cdr alternatives))))])
                  (new alternatives)))])

  (export make-type-refinement
          type-refinement?
          type-refinement-identifier
          type-refinement-parameter
          type-refinement-predicate)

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
                                  (assert (list? refinements))
                                  (assert (fxpositive? (length refinements)))
                                  (for-each (lambda (refinement) (assert (type-refinement? refinement)))
                                            refinements)
                                  (let loop ([refinements refinements])
                                    (unless (null? refinements)
                                      (assert (not (member (car refinements) (cdr refinements))))
                                      (loop (cdr refinements)))))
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
                                        (for-each (lambda (refinement)
                                                    (assert (not (type-refinement-predicate refinement))))
                                                  refinements)])])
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
                                (for-each (lambda (t) (assert (procedure-type? t)))
                                          cases)
                                (let loop  ([cases (cdr cases)]
                                            [n (length (procedure-type-parameter-types (car cases)))]
                                            [rest? (and (procedure-type-rest-type (car cases)) #t)])
                                  (when rest? (assert (null? cases)))
                                  (unless (null? cases)
                                    (let ([m (length (procedure-type-parameter-types (car cases)))])
                                      (assert (fx> m n))
                                      (loop (cdr cases)
                                            m
                                            (and (procedure-type-rest-type (car cases)) #t)))))])
                  (new
                    (fold-left (lambda (acc procedure-type) (fxior acc (procedure-type-arity-mask procedure-type))) 0 cases)
                    cases)))])

  (export make-quantified-type
          quantified-type?
          quantified-type-qauntification
          quantified-type-constructor)

  (define-record-type quantified-type
    [fields qauntification constructor]
    [protocol (lambda (new)
                (lambda (qauntification constructor)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (memq qauntification '(for-all exists)))
                                (assert (procedure? constructor))
                                (assert (fxpositive? (procedure-arity-mask constructor)))
                                (let ([arity (fxfirst-bit-set (procedure-arity-mask constructor))])
                                  (assert (fxpositive? arity))
                                  (assert (type? (apply constructor (map (~~> (make-type-var (gensym))) (iota arity))))))])
                  (new qauntification constructor)))])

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

  (record-type-equal-procedure (record-type-descriptor type-var)
    (lambda (a b e?) (e? (type-var-identifier a) (type-var-identifier b))))

  (record-type-equal-procedure (record-type-descriptor value-type)
    (lambda (a b e?) (e? (value-type-value a) (value-type-value b))))

  (record-type-equal-procedure (record-type-descriptor any-type)
    (lambda (#:a #:b #:e?) #t))

  (record-type-equal-procedure (record-type-descriptor empty-type)
    (lambda (#:a #:b #:e?) #t))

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
    (lambda (a b e?) (and (e? (quantified-type-qauntification a)
                              (quantified-type-qauntification b))
                          (let ([arity0 (fxfirst-bit-set (procedure-arity-mask (quantified-type-constructor a)))]
                                [arity1 (fxfirst-bit-set (procedure-arity-mask (quantified-type-constructor b)))])
                            (and  (= arity0 arity1)
                                  todo)))))

  (record-type-equal-procedure (record-type-descriptor nominal-type)
    (lambda (a b e?) (and (e? (nominal-type-identifier a) (nominal-type-identifier b))
                          (e? (nominal-type-upper-parameters a)
                              (nominal-type-upper-parameters b))
                          (e? (nominal-type-lower-parameters a)
                              (nominal-type-lower-parameters b))))))

; DONE type-var
; DONE value-type
; DONE any-type
; DONE empty-type
; TODO one-of-type
; TODO nominal-type
; DONE procedure-type
; DONE case-procedure-type
; DOING quantified-type
