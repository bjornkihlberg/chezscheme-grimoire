#!chezscheme

(library (proof-check core)
  (export define-axiom
          location
          with-fresh-proof-context
          proof-time-run
          prove!
          disprove!
          activate-effect!
          deactivate-effect!
          set-type-of!
          set-not-type-of!
          proofs
          disproofs
          active-effects
          types
          not-types
          proof-violation
          make-proof-condition
          proof-condition?
          make-dynamic-input
          dynamic-input?
          dynamic-input-name
          compile-time?)

  (import (chezscheme)
          (only (utilities) remove1)
          (only (amb) current-amb-generation on-backtrack!)
          (dbg))

  (meta define location (make-parameter #f))

  (meta define-condition-type &proof &condition make-proof-condition proof-condition?)

  (meta define (proof-violation who form subform message . irritants)
    (if form
        (raise (condition (make-proof-condition)
                          (make-message-condition message)
                          (make-who-condition who)
                          (make-irritants-condition irritants)
                          (make-format-condition)
                          (make-syntax-violation form subform)))
        (raise (condition (make-proof-condition)
                          (make-message-condition message)
                          (make-who-condition who)
                          (make-irritants-condition irritants)
                          (make-format-condition)))))

  (meta define-record-type proof-context
    [fields amb-generation proofs disproofs active-effects types not-types]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 '() '() '() '() '())]
                  [(g ps ds es ts nts)
                    (assert (integer? g))
                    (assert (exact? g))
                    (assert (nonnegative? g))
                    (assert (list? ps))
                    (assert (list? ds))
                    (assert (list? es))
                    (assert (list? ts))
                    (assert (list? nts))
                    (new g ps ds es ts nts)]))])

  (meta define proof-checking
    (make-parameter (make-proof-context)
      (lambda (ctx)
        (if (proof-context? ctx)
            ctx
            (errorf 'proof-checking "expected (proof-context? ctx) but got ~s" ctx)))))

  (define-syntax with-fresh-proof-context
    (syntax-rules ()
      [(_ body body* ...)
        (parameterize ([proof-checking (make-proof-context)])
          body body* ...)]))

  (define-syntax proof-time-run
    (syntax-rules ()
      [(_ body body* ...)
        (let-syntax ([m (lambda (code) (fluid-let-syntax ([compile-time? (make-compile-time-value #t)]) body body* ...) #'(begin))])
          (m))]))

  (meta define (prove! proof)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (cons proof (proof-context-proofs ctx-0))
          (proof-context-disproofs ctx-0)
          (proof-context-active-effects ctx-0)
          (proof-context-types ctx-0)
          (proof-context-not-types ctx-0)))))

  (meta define (disprove! proof)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (proof-context-proofs ctx-0)
          (cons proof (proof-context-disproofs ctx-0))
          (proof-context-active-effects ctx-0)
          (proof-context-types ctx-0)
          (proof-context-not-types ctx-0)))))

  (meta define (activate-effect! effect)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (proof-context-proofs ctx-0)
          (proof-context-disproofs ctx-0)
          (cons effect (proof-context-active-effects ctx-0))
          (proof-context-types ctx-0)
          (proof-context-not-types ctx-0)))))

  (meta define (deactivate-effect! effect)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (proof-context-proofs ctx-0)
          (proof-context-disproofs ctx-0)
          (or (remove1 effect (proof-context-active-effects ctx-0))
              (proof-context-active-effects ctx-0))
          (proof-context-types ctx-0)
          (proof-context-not-types ctx-0)))))

  (meta define (set-type-of! e t)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (proof-context-proofs ctx-0)
          (proof-context-disproofs ctx-0)
          (proof-context-active-effects ctx-0)
          (cons (cons e t) (proof-context-types ctx-0))
          (proof-context-not-types ctx-0)))))

  (meta define (set-not-type-of! e t)
    (let ([ctx-0 (proof-checking)]
          [gen-0 (current-amb-generation)])
      (when (< (proof-context-amb-generation ctx-0) gen-0) (on-backtrack! (lambda () (proof-checking ctx-0))))
      (proof-checking
        (make-proof-context
          gen-0
          (proof-context-proofs ctx-0)
          (proof-context-disproofs ctx-0)
          (proof-context-active-effects ctx-0)
          (proof-context-types ctx-0)
          (cons (cons e t) (proof-context-not-types ctx-0))))))

  (meta define (proofs) (proof-context-proofs (proof-checking)))
  (meta define (disproofs) (proof-context-disproofs (proof-checking)))
  (meta define (active-effects) (proof-context-active-effects (proof-checking)))
  (meta define (types) (proof-context-types (proof-checking)))
  (meta define (not-types) (proof-context-not-types (proof-checking)))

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
                (meta define (f-ct loc) (lambda params (fluid-let-syntax ([compile-time? (make-compile-time-value #t)]) (parameterize ([location loc]) ct ct* ...))))
                (define (f-rt . params) body)
                (define-syntax f
                  (make-variable-transformer
                    (lambda (code)
                      (lambda (lookup)
                        (syntax-case code ()
                          [id (identifier? #'id) (if (lookup #'compile-time?) #'(f-ct #'id) #'f-rt)]
                          [(m n _) (free-identifier=? #'m #'set!) (syntax-violation 'set! "unable to mutate immutable definition" code #'n)]
                          [(m . args)
                            (if (lookup #'compile-time?)
                                #`((f-ct #'#,code) . args)
                                #'(f-rt . args))]))))))))]))

  (meta eval-when (eval)
    (record-writer (record-type-descriptor dynamic-input)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[dynamic-input ")
        (wr (dynamic-input-name r) textual-output-port)
        (put-char textual-output-port #\])))))
