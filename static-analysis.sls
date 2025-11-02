#!chezscheme

(library (static-analysis)
  (export who
          where
          define-axiom
          register-static-analysis-context-on-backtrack!
          with-fresh-static-analysis-context
          static-analysis-time-run
          get-static-analysis-context-state
          make-dynamic-input
          dynamic-input?
          dynamic-input-name
          compile-time?)

  (import (chezscheme)
          (only (amb)
            on-backtrack!
            current-amb-generation))

  (meta define-record-type dynamic-input
    [fields name])

  (meta define-record-type context
    [fields amb-generation state]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 (make-hashtable symbol-hash symbol=? 0))]
                  [(generation state)
                    (assert (integer? generation))
                    (assert (exact? generation))
                    (assert (nonnegative? generation))
                    (assert (symbol-hashtable? state))
                    (new generation state)]))])

  (meta define static-analysis-context
    (make-parameter (make-context)
      (lambda (context)
        (if (context? context)
            context
            (errorf 'static-analysis-context "expected context? but got ~s" context)))))

  (meta define (get-static-analysis-context-state)
    (context-state (static-analysis-context)))

  (meta define (register-static-analysis-context-on-backtrack!)
    (let ([context-0 (static-analysis-context)]
          [generation-0 (current-amb-generation)])
      (when (< (context-amb-generation context-0) generation-0)
        (static-analysis-context (make-context generation-0 (hashtable-copy (context-state context-0) #t)))
        (on-backtrack! (lambda () (static-analysis-context context-0))))))

  (define-syntax with-fresh-static-analysis-context
    (syntax-rules ()
      [(_ body body* ...)
        (parameterize ([static-analysis-context (make-context)])
          body body* ...)]))

  (define-syntax static-analysis-time-run
    (syntax-rules ()
      [(_ body body* ...)
        (let-syntax ([m (lambda (code) (fluid-let-syntax ([compile-time? (make-compile-time-value #t)]) body body* ...) #'(begin))])
          (m))]))

  (define-syntax compile-time? (make-compile-time-value #f))

  (meta define who (make-parameter #f))

  (meta define where (make-parameter #f))

  (define-syntax (define-axiom code)
    (syntax-case code ()
      [(_ (f . params) ct ct* ... f-rt)
        (let ([f-name (symbol->string (datum f))])
          (with-syntax ([f-ct (datum->syntax #'f (string->symbol (string-append "compile-time::" f-name)))])
            #`(begin
                (meta define (f-ct stx) (lambda params
                                          (fluid-let-syntax ([compile-time? (make-compile-time-value #t)])
                                            (parameterize ([who 'f] [where stx])
                                              ct ct* ...))))
                (define-syntax f
                  (make-variable-transformer
                    (lambda (code)
                      (lambda (lookup)
                        (syntax-case code ()
                          [id (identifier? #'id) (if (lookup #'compile-time?) #'(f-ct #'id) #'f-rt)]
                          [(m n _) (free-identifier=? #'m #'set!) (syntax-violation 'set! "unable to mutate immutable definition" code #'n)]
                          [(m . args)
                            (let ([param-n #,(length (syntax->list #'params))]
                                  [arg-n (length (syntax->list #'args))])
                              (unless (= param-n arg-n)
                                (syntax-violation 'f
                                  (format "expected ~r argument~:p but got ~r argument~:p in" param-n arg-n)
                                  code))
                              (if (lookup #'compile-time?)
                                  #`((f-ct #'#,code) . args)
                                  #'(f-rt . args)))]))))))))]))

  (meta eval-when (eval)
    (record-type-equal-procedure (record-type-descriptor dynamic-input)
      (lambda (a b e?) (e? (dynamic-input-name a) (dynamic-input-name b))))

    (record-writer (record-type-descriptor dynamic-input)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[dynamic-input ")
        (wr (dynamic-input-name r) textual-output-port)
        (put-char textual-output-port #\])))))
