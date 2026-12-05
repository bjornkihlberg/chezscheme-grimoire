#!chezscheme

(library (immutable-record)
  (export define-immutable-record)

  (import (chezscheme))

  (define-syntax (define-immutable-record code)
    (syntax-case code ()
      [(_ formals) #'(define-immutable-record formals #f)]
      [(_ formals protocol) #'(define-immutable-record formals protocol #f)]
      [(_ (name field* ...) protocol writer)
        (begin
          (unless (identifier? #'name) (syntax-violation 'define-immutable-record "expected identifier? but got" #'name))
          (for-each
            (lambda (field)
              (unless (identifier? field) (syntax-violation 'define-immutable-record "expected identifier? but got" field)))
            #'(field* ...))
          (let ([record-name (symbol->string (datum name))]
                [field-count (length #'(field* ...))])
            (with-syntax ([(field-accessor* ...) (map (lambda (x) (datum->syntax x (string->symbol (string-append record-name "-" (symbol->string (syntax->datum x)))))) #'(field* ...))]
                          [(field-index* ...) (iota field-count)]
                          [record-name-rtd (datum->syntax #'name (string->symbol (string-append record-name "-rtd")))]
                          [make-record-name (datum->syntax #'name (string->symbol (string-append "make-" record-name)))]
                          [unsafe-make-record-name (datum->syntax #'name (string->symbol (string-append "unsafe-make-" record-name)))]
                          [record-name? (datum->syntax #'name (string->symbol (string-append record-name "?")))])
              #`(define-values (record-name-rtd make-record-name unsafe-make-record-name record-name? field-accessor* ...)
                  (begin
                    (when protocol
                      (unless (procedure? protocol) (syntax-violation 'define-immutable-record "expected procedure? but got" #'protocol))
                      (unless (logbit? 1 (procedure-arity-mask protocol)) (syntax-violation 'define-immutable-record "expected arity 1 in" #'protocol)))
                    (when writer
                      (unless (procedure? writer) (syntax-violation 'define-immutable-record "expected procedure? but got" #'writer))
                      (unless (logbit? 3 (procedure-arity-mask writer)) (syntax-violation 'define-immutable-record "expected arity 3 in" #'writer)))
                    (let ([rtd (make-record-type-descriptor 'name #f #f #f #f '(#,field-count . 0))])
                      (let ([rcd (make-record-constructor-descriptor rtd #f protocol)]
                            [field-accessor* (record-accessor rtd field-index*)] ...)
                        (record-type-equal-procedure rtd
                          (lambda (a b e?) (and (e? (field-accessor* a) (field-accessor* b)) ...)))
                        (record-writer rtd
                          (or writer
                              (lambda (self textual-output-port wr)
                                (put-string textual-output-port "#[")
                                (put-string textual-output-port #,record-name)
                                (begin
                                  (put-char textual-output-port #\space)
                                  (wr (field-accessor* self) textual-output-port)) ...
                                (put-char textual-output-port #\]))))
                        (record-type-hash-procedure rtd (lambda (r hash) (hash (list (field-accessor* r) ...))))
                        (values rtd
                                (record-constructor rcd)
                                (record-constructor rtd)
                                (record-predicate rtd)
                                field-accessor* ...))))))))])))
