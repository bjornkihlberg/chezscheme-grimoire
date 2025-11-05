#!chezscheme

(library (type-checking core)
  (export lookup
          type-of
          :-
          type?
          type-identifier
          type-arguments
          type-predicate
          type>=?
          define-data-type
          define-typed)

  (import (chezscheme)
          (dbg))

  (meta define type-environment)

  (meta define rho (make-parameter #f))

  (meta define lookup
    (case-lambda
      [(id)
        (assert (identifier? id))
        ((assert (rho)) id)]
      [(id key)
        (assert (identifier? id))
        (assert (identifier? key))
        ((assert (rho)) id key)]))

  (meta define (type-of x)
    (if (identifier? x)
        (lookup x #'type-environment)))

  (meta define-record-type type
    [fields identifier arguments predicate])

  (meta define (type>=? t0 t1)
    (cond [(type? t0) ((type-predicate t0) t1)]
          [(vector? t0)
            (and
              (vector? t1)
              (= (vector-length t0) (vector-length t1))
              (for-all type>=?
                (vector->list t0)
                (vector->list t1)))]
          [(pair? t0) (and (pair? t1) (type>=? (car t0) (car t1)) (type>=? (cdr t0) (cdr t1)))]
          [else (equal? t0 t1)]))

  (define-syntax (define-data-type code)
    (syntax-case code ()
      [(_ name body)
        #`(let-syntax ([id (identifier-syntax '#,(datum->syntax #'name (gensym (string-append "type-id::" (symbol->string (datum name))))))])
            (meta define name
              (letrec ([self (delay (make-type id '()
                                      (lambda (u)
                                        (let-syntax ([name (identifier-syntax (self))])
                                          (if (and (type? u) (eq? (type-identifier u) id))
                                              (null? (type-arguments u))
                                              (body u))))))])
                (self))))]
      [(_ (name . params) body)
        #'(let-syntax ([id (identifier-syntax '#,(datum->syntax #'name (gensym (string-append "type-id::" (symbol->string (datum name))))))])
            (meta define (name . params)
              (make-type id params
                (lambda (u)
                  (if (and (type? u) (eq? (type-identifier u) id))
                      (type>=? params (type-arguments u))
                      body)))))]))

  (define-syntax :-
    (syntax-rules ()
      [(_ body body* ... e)
        (let-syntax ([m (lambda (code) (lambda (lookup) (parameterize ([rho lookup]) body body* ... e)))])
          (m))]))

  (define-syntax (define-typed code)
    (syntax-case code (-> :)
      [(_ (name [param* param-type*] ...) #| -> body-type (:- ct-param* ...) |# body body* ...)
        #'(define (name param* ...)
            (define-property param* type-environment param-type*) ...
            body body* ...)])))
