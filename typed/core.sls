#!chezscheme

(library (typed core)
  (export type-namespace
          identifier-namespace
          lookup
          lookup-local
          type-error
          &type
          make-type-condition
          type-condition?
          write-type
          local-variable-scope
          eval-type
          compile-typed
          Void)

  (import (chezscheme)
          (static-analysis type-checker simple)
          (only (utilities) ~~> unique-identifiers?)
          (dbg))

  (define type-namespace)
  (define identifier-namespace)

  (define local-variable-scope
    (make-parameter '()
      (lambda (local-variable-scope)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (list? local-variable-scope))
                      (for-each
                        (lambda (local-variable-binding)
                          (assert (pair? local-variable-binding))
                          (assert (identifier? (car local-variable-binding)))
                          (assert (type? (cdr local-variable-binding))))
                        local-variable-scope)])
        local-variable-scope)))

  (define (lookup-local id)
    (meta-cond [(fx= (debug-level) 3) (assert (identifier? id))])
    (cond [(assp (~~> (free-identifier=? <> id)) (local-variable-scope)) => cdr]
          [else #f]))

  (define lookup
    (make-parameter (case-lambda [(#:id) #f] [(#:id #:key) #f])
      (lambda (lookup)
        (meta-cond [(fx= (debug-level) 3)
                      (assert (procedure? lookup))
                      (assert (logbit? 1 (procedure-arity-mask lookup)))
                      (assert (logbit? 2 (procedure-arity-mask lookup)))])
        lookup)))

  (define-condition-type &type &condition make-type-condition type-condition?)

  (define (type-error expr msg . irritants)
    (raise (condition (make-type-condition)
                      (make-who-condition "type checker")
                      (make-syntax-violation expr #f)
                      (make-message-condition msg)
                      (make-irritants-condition irritants)
                      (make-format-condition))))

  (define Void-id '#:Void)
  (define Void (make-data-type Void-id))

  (define (write-type obj)
    (meta-cond [(zero? (optimize-level))
                  (unless (or (type? obj) (row? obj))
                    (assertion-violationf 'write-type
                      "expected (or (type? obj) (row? obj)) but got ~s"
                      obj))])
    (cond [(meta-type? obj) (format #f "~s" (meta-type-id obj))]
          [(skolem-type? obj) (format #f "~s" (skolem-type-id obj))]
          [(meta-row? obj) (format #f "~s" (meta-row-id obj))]
          [(skolem-row? obj) (format #f "~s" (skolem-row-id obj))]
          [(type-row? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-char textual-output-port #\()
                (unless (null? (type-row-types obj))
                  (let ([k/t (car (type-row-types obj))])
                    (put-char textual-output-port #\{)
                    (write (car k/t) textual-output-port)
                    (put-string textual-output-port ": ")
                    (put-string textual-output-port (write-type (cdr k/t)))
                    (put-char textual-output-port #\}))
                  (for-each
                    (lambda (k/t)
                      (put-char textual-output-port #\space)
                      (put-char textual-output-port #\{)
                      (write (car k/t) textual-output-port)
                      (put-string textual-output-port ": ")
                      (put-string textual-output-port (write-type (cdr k/t)))
                      (put-char textual-output-port #\}))
                    (cdr (type-row-types obj))))
                (when (type-row-rest obj)
                  (put-string textual-output-port " | ")
                  (put-string textual-output-port (write-type (type-row-rest obj))))
                (put-char textual-output-port #\))))]
          [(Vector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(Vector ~s ~a)"
                  (vector-ref (data-type-covariants obj) 0)
                  (write-type (vector-ref (data-type-covariants obj) 1)))
                (format #f "(Vector ~a)"
                  (write-type (vector-ref (data-type-covariants obj) 1))))]
          [(vector? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-string textual-output-port "#(")
                (unless (zero? (vector-length obj))
                  (put-string textual-output-port (write-type (vector-ref obj 0)))
                  (do ([i 1 (fx1+ i)])
                      ((>= i (vector-length obj)))
                    (put-char textual-output-port #\space)
                    (put-string textual-output-port (write-type (vector-ref obj i)))))
                (put-char textual-output-port #\))))]
          [(Symbol? obj) "Symbol"]
          [(String? obj) "String"]
          [(Char? obj) "Char"]
          [(Bool? obj) "Bool"]
          [(FxVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(FxVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "FxVector")]
          [(FlVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(FlVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "FlVector")]
          [(ByteVector? obj)
            (if (number? (vector-ref (data-type-covariants obj) 0))
                (format #f "(ByteVector ~s)" (vector-ref (data-type-covariants obj) 0))
                "ByteVector")]
          [(and (data-type? obj) (symbol=? (data-type-id obj) Void-id)) "()"]
          [(mu-type? obj) (write-type (mu-type-shell obj))]
          [(data-type? obj)
            (let ([n (vector-length (data-type-covariants obj))]
                  [m (vector-length (data-type-contravariants obj))])
              (if (and (zero? n) (zero? m))
                  (format #f "~s" (data-type-id obj))
                  (call-with-string-output-port
                    (lambda (textual-output-port)
                      (put-char textual-output-port #\()
                      (format textual-output-port "~s" (data-type-id obj))
                      (vector-for-each
                        (lambda (t)
                          (put-char textual-output-port #\space)
                          (put-string textual-output-port (write-type t)))
                        (data-type-contravariants obj))
                      (vector-for-each
                        (lambda (t)
                          (put-char textual-output-port #\space)
                          (put-string textual-output-port (write-type t)))
                        (data-type-covariants obj))
                      (put-char textual-output-port #\))))))]
          [(function-type? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-string textual-output-port "(ꟛ")
                (vector-for-each
                  (lambda (t)
                    (put-char textual-output-port #\space)
                    (put-string textual-output-port (write-type t)))
                  (function-type-parameter-types obj))
                (put-char textual-output-port #\space)
                (put-string textual-output-port (write-type (function-type-return-type obj)))
                (put-char textual-output-port #\))))]
          [(universal-type? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-string textual-output-port "(∀")
                (let ([ts (let loop ([acc '()] [kinds (universal-type-kinds obj)])
                            (if (null? kinds)
                                (reverse acc)
                                (loop (cons (if (eq? (car kinds) 'type)
                                                (make-meta-type)
                                                (make-meta-row))
                                            acc)
                                      (cdr kinds))))])
                  (for-each (lambda (t)
                              (put-char textual-output-port #\space)
                              (put-string textual-output-port (write-type t)))
                            ts)
                  (put-string textual-output-port " => ")
                  (put-string textual-output-port (write-type (apply (universal-type-procedure obj) ts))))
                (put-char textual-output-port #\))))]
          [(union-type? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-string textual-output-port "(or")
                (for-each (lambda (t)
                            (put-char textual-output-port #\space)
                            (put-string textual-output-port (write-type t)))
                          (union-type-alternatives obj))
                (put-char textual-output-port #\))))]
          [(refined-type? obj)
            (call-with-string-output-port
              (lambda (textual-output-port)
                (put-string textual-output-port "(? ")
                (put-string textual-output-port (write-type (refined-type-type obj)))
                (for-each
                  (lambda (k/r)
                    (put-string textual-output-port " [")
                    (write (car k/r) textual-output-port)
                    (put-char textual-output-port #\space)
                    (write (cdr k/r) textual-output-port)
                    (put-char textual-output-port #\]))
                  (refined-type-refinements obj))
                (put-char textual-output-port #\))))]
          [(number-type? obj)
            (cond [(eq? obj Exact-Complex) "Exact-Complex"]
                  [(eq? obj Inexact-Complex) "Inexact-Complex"]
                  [(eq? obj Rational-Complex) "Rational-Complex"]
                  [(eq? obj Real) "Real"]
                  [(eq? obj Positive-Real) "Positive-Real"]
                  [(eq? obj Negative-Real) "Negative-Real"]
                  [(eq? obj Nonpositive-Real) "Nonpositive-Real"]
                  [(eq? obj Nonnegative-Real) "Nonnegative-Real"]
                  [(eq? obj Rational) "Rational"]
                  [(eq? obj Positive-Rational) "Positive-Rational"]
                  [(eq? obj Negative-Rational) "Negative-Rational"]
                  [(eq? obj Nonpositive-Rational) "Nonpositive-Rational"]
                  [(eq? obj Nonnegative-Rational) "Nonnegative-Rational"]
                  [(eq? obj Int) "Int"]
                  [(eq? obj Positive-Int) "Positive-Int"]
                  [(eq? obj Negative-Int) "Negative-Int"]
                  [(eq? obj Nonpositive-Int) "Nonpositive-Int"]
                  [(eq? obj Nonnegative-Int) "Nonnegative-Int"]
                  [(eq? obj Float) "Float"]
                  [(eq? obj Positive-Float) "Positive-Float"]
                  [(eq? obj Negative-Float) "Negative-Float"]
                  [(eq? obj Nonpositive-Float) "Nonpositive-Float"]
                  [(eq? obj Nonnegative-Float) "Nonnegative-Float"]
                  [else (meta-cond [(fx= (debug-level) 3) (assert (eq? obj Complex))])
                        "Complex"])]
          [else (format #f "~s" obj)]))

  (define (eval-type texpr)
    (let* ([lookup (lookup)] [lookup (lambda (id) (lookup id #'type-namespace))])
      (let eval-type ([texpr texpr])
        (syntax-case texpr (quote lambda or)
          [() Void]
          [(or _ ... . _)
            (syntax-case texpr ()
              [(_ e* ...) (apply make-union-type (map eval-type #'(e* ...)))]
              [_ (syntax-violation (datum or) "illegal union form" texpr)])]
          [(lambda _ ... . _)
            (syntax-case texpr ()
              [(_ (arg* ...) ret)
                (let ([args (vector-map eval-type (list->vector #'(arg* ...)))]
                      [rets (eval-type #'ret)])
                  (meta-cond [(fx= (debug-level) 3)
                                (vector-for-each (~~> (assert (type? <>))) args)
                                (assert (type? rets))])
                  (make-function-type args rets))]
              [(m _ ... . _) (syntax-violation (datum m) (format #f "expected (~s (e* ...) e) but got" (datum m)) texpr)])]
          [(quote _ ... . _)
            (syntax-case texpr ()
              [(_ ()) '()]
              [(_ e) (identifier? #'e) (datum e)]
              [(m _ ... . _) (syntax-violation (datum m) "expected null- or symbol-literal but got" texpr)])]
          [(e _ ... . _) (not (identifier? #'e)) (syntax-violation 'eval-type "expected identifier but got" texpr #'e)]
          [(_ _ ... . es) (not (null? (datum es))) (syntax-violation 'eval-type "expected (e ...) but got" texpr #'es)]
          [(e e* ...)
            (cond [(lookup #'e) =>
                    (lambda (type-constructor)
                      (unless (procedure? type-constructor)
                        (type-error texpr
                          "~a is not a type constructor and can't be applied in"
                          (write-type type-constructor)))
                      (let ([es #'(e* ...)])
                        (unless (logbit? (length es) (procedure-arity-mask type-constructor))
                          (type-error texpr
                            "type constructor ~a has bitmask ~a but was applied on ~r argument~:p in"
                            (format #f "~s" (datum e))
                            (parameterize ([print-radix 2])
                              (format #f "~s" (procedure-arity-mask type-constructor)))
                            (length es)))
                        (let ([result (apply type-constructor (map eval-type es))])
                          (meta-cond [(fx= (debug-level) 3) (assert (type? result))])
                          result)))]
                  [else (type-error #'e "unknown type")])]
          [#(e* ...) (list->vector (map eval-type #'(e* ...)))]
          [e
            (if (identifier? #'e)
                (cond [(lookup #'e) => (lambda (type)
                        (if (procedure? type)
                            (if (logbit? 0 (procedure-arity-mask type))
                                (let ([result (type)])
                                  (meta-cond [(fx= (debug-level) 3) (assert (type? result))])
                                  result)
                                (type-error #'e "expected application form for type constructor"))
                            (begin
                              (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                              type)))]
                      [else (type-error #'e "unknown type")])
                (let ([x (datum e)])
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (or (number? x)
                                            (string? x)
                                            (boolean? x)
                                            (char? x)
                                            (fxvector? x)
                                            (flvector? x)
                                            (bytevector? x)
                                            (eof-object? x)))])
                  (datum e)))]))))

  (define compile-typed
    (case-lambda
      [(expr type) (compile-typed expr type initial-state)]
      [(expr type state)
        (let ([lookup (lookup)])
          (let compile-typed ([expr expr] [type type] [state state])
            (meta-cond [(fx= (debug-level) 3)
                          (assert (type? type))
                          (assert (state? state))])
            (let ([type (lookup-type type state)])
              (syntax-case expr ()
                [() (syntax-violation 'compile-typed "unknown literal" expr)]
                [(e e* ... . es)
                  (cond [(and (identifier? #'e)
                              (or (lookup-local #'e)
                                  (let ([r (lookup #'e #'identifier-namespace)])
                                    (and r (eq? (car r) 'type) (cdr r))))) =>
                          (rec loop
                            (lambda (var-type)
                              (meta-cond [(fx= (debug-level) 3) (assert (type? var-type))])
                              (unless (null? (datum es)) (syntax-error expr "illegal application form"))
                              (cond [(universal-type? var-type) (loop (universal-type/metas var-type))]
                                    [(function-type? var-type)
                                      (let ([n0 (vector-length (function-type-parameter-types var-type))]
                                            [n1 (length #'(e* ...))])
                                        (unless (= n0 n1) (type-error expr "expected ~r argument~:p but ~r in" n0 n1)))
                                      (let loop  ([state  (or (:> type (function-type-return-type var-type) state)
                                                              (type-error expr "~a is not a supertype of ~a in"
                                                                (write-type type)
                                                                (write-type (function-type-return-type var-type))))]
                                                  [args #'(e* ...)]
                                                  [types (vector->list (function-type-parameter-types var-type))]
                                                  [acc '()])
                                        (if (null? args)
                                            (values #`(e #,@(reverse acc)) state)
                                            (let-values ([(stx state) (compile-typed (car args) (car types) state)])
                                              (loop state (cdr args) (cdr types) (cons stx acc)))))]
                                    [else (type-error #'e "expected function type but got ~a in" (write-type var-type))])))]
                        [(and (identifier? #'e)
                              (lookup #'e #'identifier-namespace)) =>
                          (lambda (typed-expander)
                            (meta-cond [(fx= (debug-level) 3)
                                          (assert (pair? typed-expander))
                                          (assert (symbol=? (car typed-expander) 'expander))
                                          (assert (procedure? (cdr typed-expander)))
                                          (assert (logbit? 3 (procedure-arity-mask (cdr typed-expander))))])
                            ((cdr typed-expander) state type expr))]
                        [(not (null? (datum es))) (syntax-error expr "illegal application form")]
                        [else (let loop ([acc '()] [arg-types '()] [args #'(e* ...)] [state state])
                                (if (null? args)
                                    (let-values ([(stx state) (compile-typed #'e (make-function-type (list->vector (reverse arg-types)) type) state)])
                                      (values #`(#,stx #,@(reverse acc)) state))
                                    (let ([arg-type (make-meta-type)])
                                      (let-values ([(stx state) (compile-typed (car args) arg-type state)])
                                        (loop (cons stx acc) (cons arg-type arg-types) (cdr args) state)))))])]
                [#(e* ...)
                  (cond [(vector? type)
                          (let ([n (length #'(e* ...))])
                            (unless (= n (vector-length type))
                              (type-error expr
                                "expected ~r item~:p in vector literal but got ~r item~:p in"
                                (vector-length type)
                                n)))
                          (let loop ([es #'(e* ...)] [i 0] [state state] [acc '()])
                            (if (null? es)
                                (values #`(quasiquote #(#,@(reverse acc))) state)
                                (let-values ([(stx state) (compile-typed (car es) (vector-ref type i) state)])
                                  (loop (cdr es) (fx1+ i) state (cons #`(unquote #,stx) acc)))))]
                        [(Vector? type)
                          (when (number? (vector-ref (data-type-covariants type) 0))
                            (let ([n (length #'(e* ...))])
                              (unless (= n (vector-ref (data-type-covariants type) 0))
                                (type-error expr
                                  "expected ~r item~:p in vector literal but got ~r item~:p in"
                                  (vector-ref (data-type-covariants type) 0)
                                  n))))
                          (let ([type (vector-ref (data-type-covariants type) 1)])
                            (let loop ([es #'(e* ...)] [state state] [acc '()])
                              (if (null? es)
                                  (values #`(quasiquote #(#,@(reverse acc))) state)
                                  (let-values ([(stx state) (compile-typed (car es) type state)])
                                    (loop (cdr es) state (cons #`(unquote #,stx) acc))))))]
                        [else (type-error expr "~a is not inhabited by vector" (write-type type))])]
                [e
                  (if (identifier? #'e)
                      (cond [(lookup-local #'e) =>
                              (lambda (variable-type)
                                (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                                (cond [(:> type variable-type state) => (~~> (values #'e <>))]
                                      [else (type-error #'e "~a is not a supertype of ~a in"
                                              (write-type type)
                                              (write-type (lookup-type variable-type state)))]))]
                            [(lookup #'e #'identifier-namespace) =>
                              (lambda (binding)
                                (meta-cond [(fx= (debug-level) 3)
                                              (assert (pair? binding))
                                              (assert (memq (car binding) '(type expander)))])
                                (record-case binding
                                  [expander typed-expander (syntax-violation (datum e) "not identifier syntax" #'e)]
                                  [type identifier-type
                                    (meta-cond [(fx= (debug-level) 3) (assert (type? identifier-type))])
                                    (cond [(:> type identifier-type state) => (~~> (values #'e <>))]
                                          [else (type-error #'e "~a is not a supertype of ~a in"
                                                  (write-type type)
                                                  (write-type (lookup-type identifier-type state)))])]))]
                            [else (syntax-violation 'compile-typed "untyped identifier" #'e)])
                      (cond [(:> type (datum e) state) => (~~> (values #'e <>))]
                            [else (type-error #'e "~a is not inhabited by" (write-type type))]))]))))])))
