#!chezscheme

(library (type-checking core)
  (export type-check
          typed-annotation?
          typed-annotation-type
          typed-annotation-code
          type?
          type-identifier
          type-arguments
          type-predicate
          type>=?
          :-
          ->
          define-data-type
          define-typed)

  (import (chezscheme)
          (dbg))

  (meta define type-environment)

  (meta define-record-type typed-annotation
    [fields type code])

  (meta define-record-type type
    [fields identifier arguments predicate])

  (meta define (typish? expr)
    #t)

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
        #`(let-syntax ([id (identifier-syntax '#,(datum->syntax #'name (gensym (symbol->string (datum name)))))])
            (meta define name
              (letrec ([self (delay (make-type id '()
                                      (lambda (u)
                                        (let-syntax ([name (identifier-syntax (self))])
                                          (if (and (type? u) (eq? (type-identifier u) id))
                                              (null? (type-arguments u))
                                              (body u))))))])
                (self))))]
      [(_ (name . params) body)
        #'(let-syntax ([id (identifier-syntax '#,(datum->syntax #'name (gensym (symbol->string (datum name)))))])
            (meta define (name . params)
              (make-type id params
                (lambda (u)
                  (if (and (type? u) (eq? (type-identifier u) id))
                      (type>=? params (type-arguments u))
                      body)))))]))

  (define-syntax rt-phase (make-compile-time-value #t))

  (define-syntax :-
    (syntax-rules ()
      [(_ body body* ...)
        (let-syntax ([m (lambda #:_ (fluid-let-syntax ([rt-phase (make-compile-time-value #f)]) body body* ...))])
          (m))]))

  (define-syntax (type-check code)
    (syntax-case code ()
      [(_ type-expr expr)
        (lambda (lookup)
          (if (lookup #'rt-phase)
              #'(let-syntax ([m (lambda #:_
                                  (fluid-let-syntax ([rt-phase (make-compile-time-value #f)])
                                    (type-check type-expr expr))
                                  #'expr)])
                  (m))
              #'(let ([t type-expr] [e expr] [e-form #'expr])
                  (unless (typish? t) (syntax-violation 'type-checking "expected typish? but got" #'type-expr))
                  (unless (type>=? t e)
                    (syntax-violation 'type-checking
                      (format "type mismatch, expected ~s but got ~s in" t e)
                      e-form))
                  t)))]))

  (define-syntax (-> code) (syntax-error code "misplaced aux keyword"))

  (define-syntax (define-typed code)
    (syntax-case code (->)
      [(_ (name [param* param-type*] ...) -> body-type #|  (:- ct-param* ...) |# body* ... body)
        (with-syntax ([(rt::param* ...) (generate-temporaries #'(param* ...))]
                      [(ct::param* ...) (generate-temporaries #'(param* ...))])
          #'(define (name rt::param* ...)
              (meta define ct::param* param-type*) ...
              (let-syntax ([param*
                              (make-variable-transformer
                                (lambda (code)
                                  (lambda (lookup)
                                    (syntax-case code ()
                                      [id (identifier? #'id) (if (lookup #'rt-phase) #'rt::param* #'ct::param*)]
                                      [(m id _) (and (free-identifier=? #'m #'set!) (identifier? #'id))
                                        (syntax-violation 'set! (format "immutable variable") code #'id)]
                                      [(_ param-arg* (... ...))
                                        todo]))))]
                            ...)
                body* ...
                (:- (let ([body-stx #'body] [t body-type] [x body])
                      (if (type>=? t x)
                          body-stx
                          (syntax-violation 'type-checking (format "expected ~s but got ~s in" t x) body-stx)))))))]))

  (meta eval-when (eval)
    (record-writer (record-type-descriptor type)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[type ")
        (wr (type-identifier r) textual-output-port)
        (put-char textual-output-port #\])))))
