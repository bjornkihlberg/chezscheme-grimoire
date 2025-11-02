#!chezscheme

(library (static-types)
  (export make-type
          type?
          type-identifier
          type-arguments
          type-unifier
          lookup-type
          set-type-of!
          type-of
          type>=?)

  (import (chezscheme)
          (static-analysis))

  (meta define-record-type type
    [fields identifier arguments unifier])

  (define-syntax type-checking-context-key (identifier-syntax '#:type-checking-context-key))

  (meta define (lookup-type e)
    (unless (dynamic-input? e) (assertion-violationf 'lookup-type "expected dynamic input but got ~s" e))
    (let ([key/types (symbol-hashtable-ref-cell (get-static-analysis-context-state) type-checking-context-key)])
      (and key/types (cond [(assoc (dynamic-input-name e) (cdr key/types)) => cdr] [else #f]))))

  (meta define (set-type-of! e type)
    (unless (dynamic-input? e) (assertion-violationf 'set-type-of! "expected dynamic input but got ~s" e))
    (assert (not (dynamic-input? type)))
    (symbol-hashtable-update!
      (get-static-analysis-context-state)
      type-checking-context-key
      (lambda (names/types) (cons (cons (dynamic-input-name e) type) names/types))
      '()))

  (meta define (type-of e)
    (cond [(dynamic-input? e)
            (or (lookup-type e)
                (syntax-violation 'type-of
                  (format "untyped dynamic input ~s in expression" e)
                  (where)))]
          [(pair? e) (cons (type-of (car e)) (type-of (cdr e)))]
          [(vector? e) (vector-map type-of e)]
          [else e]))

  (meta define (type>=? t0 t1)
    (when (dynamic-input? t0) (assertion-violationf 'type>=? "untyped dynamic input t0 = ~s" t0))
    (when (dynamic-input? t1) (assertion-violationf 'type>=? "untyped dynamic input t1 = ~s" t1))
    (cond [(type? t0) ((type-unifier t0) t1)]
          [(vector? t0)
            (and
              (vector? t1)
              (= (vector-length t0) (vector-length t1))
              (for-all type>=?
                (vector->list t0)
                (vector->list t1)))]
          [(pair? t0) (and (pair? t1) (type>=? (car t0) (car t1)) (type>=? (cdr t0) (cdr t1)))]
          [else (equal? t0 t1)]))

  (meta eval-when (eval)
    (record-type-equal-procedure (record-type-descriptor type)
      (lambda (a b e?) (e? (type-identifier a) (type-identifier b))))

    (record-writer (record-type-descriptor type)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[type ")
        (wr (type-identifier r) textual-output-port)
        (unless (null? (type-arguments r))
          (put-char textual-output-port #\space)
          (wr (type-arguments r) textual-output-port))
        (put-char textual-output-port #\])))))
