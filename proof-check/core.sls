#!chezscheme

(library (proof-check core)
  (export define-axiom
          make-proof-checking-environment
          proof-checking
          compile-time-run
          prove!
          effect-active?
          push-effect!
          pop-effect!
          proof-violation-who
          proof-violation
          make-proof-condition
          proof-condition?
          make-dynamic-input
          dynamic-input?
          dynamic-input-name)

  (import (chezscheme)
          (propagator)
          (only (utilities) remove1)
          (dbg))

  (meta define proof-violation-who (make-parameter 'proof-check))

  (meta define-condition-type &proof &condition make-proof-condition proof-condition?)

  (meta define (proof-violation message . irritants)
    (raise (condition (make-proof-condition)
                      (make-message-condition message)
                      (make-who-condition (proof-violation-who))
                      (make-irritants-condition irritants))))

  (meta define (proof-checking-reducer message state)
    (record-case message
      [proof p
        (cond [(member p (vector-ref vector 0)) (values #f state)]
              [else (values #t (vector-set/copy state 0 (cons p (vector-ref state 0))))])]
      [push-effect e
        (values #t (vector-set/copy state 1 (cons e (vector-ref state 1))))]
      [pop-effect e
        (values #t
          (vector-set/copy state 1
            (or (remove1 e (vector-ref state 1))
                (errorf 'proof-checking-reducer "unable to pop ~s" e))))]
      [else (errorf 'proof-checking-reducer "unknown message ~s" message)]))

  (meta define (make-proof-checking-environment) (cell '#(() ()) proof-checking-reducer))

  (meta define proof-checking (make-parameter #f))

  (define-syntax compile-time-run
    (syntax-rules ()
      [(_ body body* ...)
        (let-syntax ([m (lambda (code) (fluid-let-syntax ([compile-time? (make-compile-time-value #t)]) body body* ...) #'(begin))])
          (m))]))

  (meta define (prove! relation)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'proof relation)))]
          [else (assertion-violation 'prove! "missing proof checking context")]))

  (meta define (effect-active? effect)
    (cond [(proof-checking) => (lambda (cell) (not (not (member effect (vector-ref (cell-state cell) 1)))))]
          [else (assertion-violation 'effect-active? "missing proof checking context")]))

  (meta define (push-effect! effect)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'push-effect effect)))]
          [else (assertion-violation 'push-effect! "missing proof checking context")]))

  (meta define (pop-effect! effect)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'pop-effect effect)))]
          [else (assertion-violation 'pop-effect! "missing proof checking context")]))

  (meta define-record-type dynamic-input
    [fields name])

  (define-syntax compile-time? (make-compile-time-value #f))

  (define-syntax (define-axiom code)
    (syntax-case code ()
      [(_ (f . params) ct ct* ... body)
        (let ([f-name (symbol->string (datum f))])
          (with-syntax ([f-ct (datum->syntax #'f (string->symbol (string-append "compile-time::" f-name)))]
                        [f-rt (datum->syntax #'f (string->symbol (string-append "run-time::"     f-name)))])
            #'(begin
                (meta define (f-ct . params) (fluid-let-syntax ([compile-time? (make-compile-time-value #t)]) ct ct* ...))
                (define (f-rt . params) body)
                (define-syntax f
                  (make-variable-transformer
                    (lambda (code)
                      (lambda (lookup)
                        (syntax-case code ()
                          [id (identifier? #'id) (if (lookup #'compile-time?) #'f-ct #'f-rt)]
                          [(m n _) (free-identifier=? #'m #'set!) (syntax-violation 'set! "unable to mutate immutable definition" code #'n)]
                          [(m . args)
                            (if (lookup #'compile-time?)
                                #'(f-ct . args)
                                #'(f-rt . args))]))))))))]))

  (meta eval-when (eval)
    (record-writer (record-type-descriptor dynamic-input)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[dynamic-input ")
        (wr (dynamic-input-name r) textual-output-port)
        (put-char textual-output-port #\])))))
