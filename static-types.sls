#!chezscheme

(library (static-types)
  (export type
          type?
          make-sum-type
          sum-type?
          sum-type-alternatives
          make-procedure-type
          procedure-type?
          procedure-type-domain/range-cases
          make-data-type
          data-type?
          data-type-identifier
          make-vec-type
          vec-type?
          vec-type-of
          integer
          floating
          str
          char
          vu8
          vfl
          vfx
          sym
          extend-method-type>=?
          lookup-type
          set-type-of!
          type>=?)

  (import (chezscheme)
          (static-analysis))

  (meta define-record-type type)

  (meta define-record-type sum-type
    [parent type]
    [fields alternatives])

  (meta define-record-type procedure-type
    [parent type]
    [fields domain/range-cases])

  (meta define-record-type data-type
    [parent type]
    [fields identifier])

  (meta define-record-type vec-type
    [parent type]
    [fields of])

  (meta define integer  (make-data-type '#:integer))
  (meta define floating (make-data-type '#:floating))
  (meta define str      (make-data-type '#:str))
  (meta define char     (make-data-type '#:char))
  (meta define vu8      (make-data-type '#:vu8))
  (meta define vfl      (make-data-type '#:vfl))
  (meta define vfx      (make-data-type '#:vfx))
  (meta define sym      (make-data-type '#:sym))

  (meta define type>=?-extensions (make-eq-hashtable))

  (meta define (extend-method-type>=? rtd procedure)
    (unless (procedure? procedure) (assertion-violationf 'extend-type>=? "expected procedure but got ~s" procedure))
    (unless (logbit? 2 (procedure-arity-mask procedure)) (assertion-violation 'extend-type>=? "expected arity/2 procedure"))
    (unless (record-type-descriptor? rtd) (assertion-violationf 'extend-type>=? "expected record type descriptor but got ~s" rtd))
    (let ([rtd/procedure (eq-hashtable-cell type>=?-extensions rtd #f)])
      (if (cdr rtd/procedure)
          (assertion-violationf 'extend-type>=? "is already extended for ~s" rtd)
          (set-cdr! rtd/procedure procedure))))

  (define-syntax type-checking-context-key (identifier-syntax '#:type-checking-context-key))

  (meta define (lookup-type name)
    (let ([key/types (symbol-hashtable-ref-cell (get-static-analysis-context-state) type-checking-context-key)])
      (and key/types (cond [(assoc name (cdr key/types)) => cdr] [else #f]))))

  (meta define (set-type-of! name type)
    (assert (not (dynamic-input? name)))
    (assert (not (dynamic-input? type)))
    (assert (not (lookup-type name)))
    (symbol-hashtable-update!
      (get-static-analysis-context-state)
      type-checking-context-key
      (lambda (names/types) (cons (cons name type) names/types))
      '()))

  (meta define (type-of e)
    (cond [(and (dynamic-input? e) (lookup-type (dynamic-input-name e)))]
          [(pair? e) (cons (type-of (car e)) (type-of (cdr e)))]
          [(vector? e) (vector-map type-of e)]
          [else e]))

  (meta define (type>=? t0 t1)
    (cond [(dynamic-input? t0) (or (equal? t0 t1) (assertion-violation 'type>=? "untyped dynamic input ~s" t0)) ]
          [(dynamic-input? t1) (assertion-violation 'type>=? "untyped dynamic input ~s" t1)]
          [(sum-type? t0)
            (if (sum-type? t1)
                (for-all (lambda (t1) (type>=? t0 t1)) (sum-type-alternatives t1))
                (exists  (lambda (t0) (type>=? t0 t1)) (sum-type-alternatives t0)))]
          [(procedure-type? t0)
            (and
              (procedure? t1)
              (for-all
                (lambda (domain/range-case)
                  (and
                    (logbit? (length (car domain/range-case)) (procedure-arity-mask t1))
                    (call-with-values
                      (lambda () (apply t1 (car domain/range-case)))
                      (lambda return-values
                        (and
                          (= (length return-values) (length (cdr domain/range-case)))
                          (for-all type>=? (cdr domain/range-case) return-values))))))
                (procedure-type-domain/range-cases t0)))]
          [(data-type? t0)
            (cond [(data-type? t1)   (equal? t0 t1)]
                  [(eq? t0 integer)  (and (integer? t1) (exact? t1))]
                  [(eq? t0 floating) (and (real? t1) (inexact? t1))]
                  [(eq? t0 str)      (string? t1)]
                  [(eq? t0 char)     (char? t1)]
                  [(eq? t0 vu8)      (bytevector? t1)]
                  [(eq? t0 vfl)      (flvector? t1)]
                  [(eq? t0 vfx)      (fxvector? t1)]
                  [(eq? t0 sym)      (symbol? t1)]
                  [else              #f])]
          [(vec-type? t0)
            (cond [(vec-type? t1) (type>=? (vec-type-of t0) (vec-type-of t1))]
                  [(vector? t1) (for-all (lambda (t1) (type>=? (vec-type-of t0) t1)) (vector->list t1))]
                  [else #f])]
          [(vector? t0)
            (and
              (vector? t1)
              (= (vector-length t0) (vector-length t1))
              (for-all type>=?
                (vector->list t0)
                (vector->list t1)))]
          [(pair? t0) (and (pair? t1) (type>=? (car t0) (car t1)) (type>=? (cdr t0) (cdr t1)))]
          [(and (type? t0) (eq-hashtable-ref-cell type>=?-extensions (record-rtd t0))) => (lambda (rtd/unifier) ((cdr rtd/unifier) t0 t1))]
          [else
            (when (type? t0) (assertion-violationf 'type>=? "not implemented for type ~s" t0))
            (equal? t0 t1)]))

  (meta eval-when (eval)
    (record-type-equal-procedure (record-type-descriptor data-type)
      (lambda (a b e?) (e? (data-type-identifier a) (data-type-identifier b))))

    (record-writer (record-type-descriptor data-type)
      (lambda (r textual-output-port wr)
        (put-string textual-output-port "#[data-type ")
        (wr (data-type-identifier r) textual-output-port)
        (put-char textual-output-port #\])))))
