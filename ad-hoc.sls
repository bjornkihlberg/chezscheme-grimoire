#!chezscheme

(library (ad-hoc)
  (export define-generic-procedure
          define-method!)

  (import (chezscheme)
          (dbg))

  (define (object->uid obj)
    (cond [(record? obj) (record-type-uid (record-rtd obj))]
          [(number? obj)
            (if (real? obj)
                (if (exact? obj)
                    (if (integer? obj) 'integer 'rational)
                    'floating)
                (if (exact? obj) 'exact-complex 'inexact-complex))]
          [(string? obj) 'string]
          [(boolean? obj) 'boolean]
          [(symbol? obj) 'symbol]
          [(pair? obj) 'pair]
          [(null? obj) 'null]
          [(char? obj) 'char]
          [(vector? obj) 'vector]
          [(fxvector? obj) 'fxvector]
          [(flvector? obj) 'flvector]
          [(bytevector? obj) 'bytevector]
          [(port? obj)
            (if (input-port? obj)
                (if (textual-port? obj) 'textual-input-port 'binary-input-port)
                (if (textual-port? obj) 'textual-output-port 'binary-output-port))]
          [else (assertion-violationf 'object->uid "unimplemented for object type of ~s" obj)]))

  (meta define method-table)

  (define-syntax (define-generic-procedure code)
    (syntax-case code ()
      [(_ name) (identifier? #'name)
        #'(begin
            (define table (make-hashtable equal-hash equal?))
            (define (method-dispatcher loc arg . args)
              (let ([id (map object->uid (cons arg args))])
                (cond [(hashtable-ref-cell table id) => (lambda (uid/method) (apply (cdr uid/method) arg args))]
                      [else (syntax-violation 'name (format "not implemented method case ~s for generic procedure" id) loc)])))
            (define-syntax name
              (make-variable-transformer
                (lambda (code)
                  (syntax-case code ()
                    [id (identifier? #'id) #'(lambda args (apply method-dispatcher #'id args))]
                    [(id arg arg* (... ...)) #'(method-dispatcher #'id arg arg* (... ...))]))))
            (define-property name method-table #'table))]
      [(_ (name arg arg* ...) body body* ...) (for-all identifier? #'(name arg arg* ...))
        #'(begin
            (define table (make-hashtable equal-hash equal?))
            (define (default-implementation arg arg* ...) body body* ...)
            (define (name arg . args) (apply (hashtable-ref table (map object->uid (cons arg args)) default-implementation) arg args))
            (define-property name method-table #'table))]))

  (define-syntax (define-method! code)
    (syntax-case code ()
      [(_ (name [arg arg-uid] [arg* arg*-uid] ...) body body* ...) (for-all identifier? #'(name arg arg* ...))
        (lambda (lookup)
          (let ([table (lookup #'name #'method-table)])
            (unless table (syntax-violation 'define-method! "methods can only be defined for generic procedures but got" #'name))
            #`(define _
                (let ([uids/stx (list (cons arg-uid #'arg-uid) (cons arg*-uid #'arg*-uid) ...)])
                  (for-each (lambda (uid/stx) (unless (symbol? (car uid/stx)) (syntax-violation 'define-method! "expected type identifier symbol but got" (cdr uid/stx))))
                            uids/stx)
                  (let* ([uids (map car uids/stx)] [uid/method (hashtable-cell #,table uids #f)])
                    (if (cdr uid/method)
                        (syntax-violation 'define-method! (format "method case ~s is already defined for generic procedure" uids) #'name)
                        (set-cdr! uid/method (lambda (arg arg* ...) body body* ...))))))))])))
