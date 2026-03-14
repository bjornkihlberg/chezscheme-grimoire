#!chezscheme

(library (language types core)
  (export)

  (import (chezscheme)
          (only (utilities) option ~~> vector-for-all vector-fold-left)
          (dbg))

  (export (rename [make-state state])
          state?
          lookup-state
          extend-state)

  (module ()
    (export make-state
            state?
            state-substitutions)

    (define-record-type (state unsafe-make-state state?)
      [fields substitutions])

    (define make-state
      (case-lambda
        [() (unsafe-make-state '())]
        [(substitutions)
          (meta-cond [(zero? (optimize-level))
                        (assert (list? substitutions))
                        (for-each (lambda (substitution)
                                    (assert (pair? substitution))
                                    (assert (symbol? (car substitution)))
                                    (if (list? (cdr substitution))
                                        (for-each (lambda (alternative) (assert (type? alternative)))
                                                  (cdr substitution))
                                        (assert (type? (cdr substitution)))))
                                  substitutions)])
          (unsafe-make-state substitutions)]))

    (export lookup-state)

    (define (lookup-state e state)
      (meta-cond [(zero? (optimize-level))
                    (assert (state? state))])
      (let loop ([e e])
        (cond [(and (symbol? e) (assq e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
              [else e])))

    (export extend-state)

    (define (extend-state var binding state)
      (meta-cond [(zero? (optimize-level))
                    (assert (state? state))
                    (assert (symbol? var))
                    (if (list? binding)
                        (for-each (lambda (alternative) (assert (type? alternative)))
                                  binding)
                        (assert (type? binding)))])
      (unsafe-make-state `([,var . ,binding] . ,(state-substitutions state)))))

  (export (rename [make-base-type base-type])
          base-type?
          base-type-value)

  (define-record-type base-type
    [fields value]
    [protocol (lambda (new)
                (lambda (value)
                  (contract (or (number? value)
                                (boolean? value)
                                (string? value)
                                (char? value)
                                (bytevector? value)
                                (fxvector? value)
                                (flvector? value))
                            value)
                  (new value)))])

  (export (rename [make-procedure-type procedure-type])
          procedure-type?
          procedure-type-return-type
          procedure-type-argument-types
          procedure-type-rest-argument-type)

  (define-record-type procedure-type
    [fields return-type argument-types rest-argument-type]
    [protocol (lambda (new)
                (rec make-procedure-type
                  (case-lambda
                  [(return-type argument-types)
                    (make-procedure-type
                      return-type
                      argument-types
                      #f)]
                  [(return-type argument-types rest-argument-type)
                    (contract (type? return-type) return-type)
                    (contract (and (list? argument-types) (for-all type? argument-types))
                              argument-types)
                    (contract (or (not rest-argument-type) (type? rest-argument-type)) rest-argument-type)
                    (new return-type argument-types rest-argument-type)])))])

  (export (rename [make-case-procedure-type case-procedure-type])
          case-procedure-type?
          case-procedure-type-cases)

  (define-record-type case-procedure-type
    [fields cases]
    [protocol (lambda (new)
                (lambda (cases)
                  (meta-cond [(zero? (optimize-level))
                                (let loop ([cases cases] [case-count 0] [ns '()] [rs '()])
                                  (if (null? cases)
                                      (assert (>= case-count 2))
                                      (begin
                                        (assert (pair? cases))
                                        (assert (procedure-type? (car cases)))
                                        (let ([n0 (length (procedure-type-argument-types (car cases)))]
                                              [r0 (not (not (procedure-type-rest-argument-type (car cases))))])
                                          (assert (for-all (lambda (n1 r1) (if r1 (< n0 n1) (or r0 (not (= n0 n1))))) ns rs))
                                          (loop (cdr cases)
                                                (add1 case-count)
                                                (cons n0 ns)
                                                (cons r0 rs))))))])
                  (new cases)))])

  (export (rename [make-nominal-type nominal-type])
          nominal-type?
          nominal-type-identifier
          nominal-type-upper-parameters
          nominal-type-lower-parameters)

  (define-record-type nominal-type
    [fields identifier upper-parameters lower-parameters]
    [protocol (lambda (new)
                (lambda (identifier upper-parameters lower-parameters)
                  (meta-cond [(zero? (optimize-level))
                                (assert (symbol? identifier))
                                (cond [(vector? upper-parameters) (assert (vector-for-all type? upper-parameters))]
                                      [(procedure? upper-parameters) (assert (logbit? 1 (procedure-arity-mask upper-parameters)))]
                                      [else (assert (not upper-parameters))])
                                (cond [(vector? lower-parameters) (assert (vector-for-all type? lower-parameters))]
                                      [else (assert (not lower-parameters))])])
                  (new identifier upper-parameters lower-parameters)))])

  (export (rename [make-forall-type forall-type])
          forall-type?
          forall-type-constructor)

  (define-record-type forall-type
    [fields constructor]
    [protocol (lambda (new)
                (lambda (constructor)
                  (contract (procedure? constructor) constructor)
                  (contract (logbit? 0 (procedure-arity-mask constructor))
                            (procedure-arity-mask constructor))
                  (new constructor)))])

  (export (rename [make-exists-type exists-type])
          exists-type?
          exists-type-constructor)

  (define-record-type exists-type
    [fields constructor]
    [protocol (lambda (new)
                (lambda (constructor)
                  (contract (procedure? constructor) constructor)
                  (contract (logbit? 0 (procedure-arity-mask constructor))
                            (procedure-arity-mask constructor))
                  (new constructor)))])

  (export (rename [make-one-of-type one-of-type])
          one-of-type?
          one-of-type-alternatives)

  (define-record-type one-of-type
    [fields alternatives]
    [protocol (lambda (new)
                (lambda (alternatives)
                  (meta-cond [(zero? (optimize-level))
                                (assert (list? alternatives))
                                (assert (>= (length alternatives) 2))
                                (for-each (lambda (alternative) (assert (type? alternative)))
                                          alternatives)])
                  (new alternatives)))])

  (export type?)

  (define (type? t)
    (or (symbol? t)
        (nominal-type? t)
        (forall-type? t)
        (exists-type? t)
        (base-type? t)
        (procedure-type? t)
        (case-procedure-type? t)
        (one-of-type? t)))

  (export type>=)

  (define type>=
    (case-lambda
      [(t0 t1) (type>= t0 t1 (make-state))]
      [(t0 t1 state)
        (let type>= ([t0 t0] [t1 t1] [state state])
          (contract (type? t0) t0)
          (contract (type? t1) t1)
          (assert (state? state))
          (cond [(and (eq? t0 t1) state)]

                [(symbol? t0)
                  (cond [(assq t0 (state-substitutions state)) =>
                          (lambda (t0/binding)
                            (if (list? (cdr t0/binding))
                                (extend-state t0 (cons t1 (cdr t0/binding)) state)
                                todo))]
                        [else (extend-state t0 (list t1) state)])]

                [(symbol? t1)
                  (assert (not (symbol? t0)))
                  (cond [(assq t0 (state-substitutions state)) => (~~> todo)]
                        [else (extend-state t1 t0 state)])]

                [(forall-type? t0)
                  (let-values ([(var-syms t0) ((forall-type-constructor t0))])
                    (type>= t0 t1 (fold-left (lambda (state var-sym) (extend-state var-sym (make-nominal-type var-sym #f #f) state)) state var-syms)))]

                [(forall-type? t1)
                  (let-values ([(#:var-syms t1) ((forall-type-constructor t1))])
                    (type>= t0 t1 state))]

                [(exists-type? t0)
                  (let-values ([(#:var-syms t0) ((exists-type-constructor t0))])
                    (type>= t0 t1 state))]

                [(exists-type? t1)
                  (let-values ([(var-syms t1) ((exists-type-constructor t1))])
                    (type>= t0 t1 (fold-left (lambda (state var-sym) (extend-state var-sym (make-nominal-type var-sym #f #f) state)) state var-syms)))]

                [(case-procedure-type? t0)
                  (option ?
                    (cond [(procedure-type? t1) (fold-left (lambda (state t0) (? (type>= t0 t1 state))) state (case-procedure-type-cases t0))]
                          [(case-procedure-type? t1) (fold-left (lambda (state t0) (? (type>= t0 t1 state))) state (case-procedure-type-cases t0))]
                          [else #f]))]

                [(procedure-type? t0)
                  (option ?
                    (cond [(procedure-type? t1)
                            (?  (if (procedure-type-rest-argument-type t1)
                                    (>= (length (procedure-type-argument-types t0))
                                        (length (procedure-type-argument-types t1)))
                                    (and
                                      (not (procedure-type-rest-argument-type t0))
                                      (=  (length (procedure-type-argument-types t0))
                                          (length (procedure-type-argument-types t1))))))
                            (let loop  ([t0-args (procedure-type-argument-types t0)]
                                        [t1-args (procedure-type-argument-types t1)]
                                        [t0-rest (procedure-type-rest-argument-type t0)]
                                        [t1-rest (procedure-type-rest-argument-type t1)]
                                        [state (? (type>= (procedure-type-return-type t0)
                                                          (procedure-type-return-type t1)
                                                          state))])
                              (cond [(pair? t0-args)
                                      (if (pair? t1-args)
                                          (loop (cdr t0-args)
                                                (cdr t1-args)
                                                t0-rest
                                                t1-rest
                                                (? (type>= (car t1-args) (car t0-args) state)))
                                          (and t1-rest
                                            (loop (cdr t0-args)
                                                  '()
                                                  t0-rest
                                                  t1-rest
                                                  (? (type>= t1-rest (car t0-args) state)))))]
                                    [(pair? t1-args) #f]
                                    [t0-rest (and t1-rest (type>= t1-rest t0-rest state))]
                                    [else state]))]
                          [(case-procedure-type? t1)
                            (exists (lambda (t1) (type>= t0 t1 state))
                                    (case-procedure-type-cases t1))]
                          [else #f]))]

                [(nominal-type? t0)
                  (option ?
                    (if (nominal-type? t1)
                        (and (eq? (nominal-type-identifier t0)
                                  (nominal-type-identifier t1))
                          (let ([state (? (cond [(vector? (nominal-type-upper-parameters t0))
                                                  (assert (vector? (nominal-type-upper-parameters t1)))
                                                  (assert (=  (vector-length (nominal-type-upper-parameters t0))
                                                              (vector-length (nominal-type-upper-parameters t1))))
                                                  (vector-fold-left
                                                    (lambda (state t0 t1) (? (type>= t0 t1 state)))
                                                    state
                                                    (nominal-type-upper-parameters t0)
                                                    (nominal-type-upper-parameters t1))]
                                                [(procedure? (nominal-type-upper-parameters t0))
                                                  (assert (eq? (nominal-type-upper-parameters t0) (nominal-type-upper-parameters t1)))
                                                  state]
                                                [else
                                                  (assert (not (nominal-type-upper-parameters t0)))
                                                  (assert (not (nominal-type-upper-parameters t1)))
                                                  state]))])
                            (cond [(nominal-type-lower-parameters t0)
                                    (assert (vector? (nominal-type-lower-parameters t0)))
                                    (assert (vector? (nominal-type-lower-parameters t1)))
                                    (assert (=  (vector-length (nominal-type-lower-parameters t0))
                                                (vector-length (nominal-type-lower-parameters t1))))
                                    (vector-fold-left
                                      (lambda (state t1 t0) (? (type>= t0 t1 state)))
                                      state
                                      (nominal-type-lower-parameters t0)
                                      (nominal-type-lower-parameters t1))]
                                  [else
                                    (assert (not (nominal-type-lower-parameters t0)))
                                    (assert (not (nominal-type-lower-parameters t1)))
                                    state])))
                        (and (base-type? t1)
                          (procedure? (nominal-type-upper-parameters t0))
                          ((nominal-type-upper-parameters t0) (base-type-value t1))
                          state)))]

                [(one-of-type? t0)
                  (if (one-of-type? t1)
                      todo
                      todo)]

                [(one-of-type? t1)
                  (assert (not (one-of-type? t0)))
                  todo]

                [else (and (equal? t0 t1) state)]))]))

  (record-type-equal-procedure (record-type-descriptor base-type)
    (lambda (a b e?)
      (e? (base-type-value a)
          (base-type-value b))))

  (record-type-equal-procedure (record-type-descriptor nominal-type)
    (lambda (a b e?)
      (e? (nominal-type-identifier a)
          (nominal-type-identifier b)))))
