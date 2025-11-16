#!chezscheme

(library (system-f)
  (export ast?
          ast-source-object)

  (import (chezscheme)
          (unification)
          (dbg))

  (export make-existential existential?)
  (define-record-type existential
    [fields name])

  (define (type? x)
    (or (existential? x)
        (literal-value? x)
        (var? x)))

  (define-record-type ast
    [fields source-object]
    [protocol (lambda (new)
                (lambda (source-object)
                  (if (source-object? source-object)
                      (new source-object)
                      (assertion-violationf 'make-ast "expected source-object? but got ~s" source-object))))])

  (define (literal-value? value)
    (or (number? value)
        (boolean? value)
        (symbol? value)
        (string? value)
        (char? value)
        (bytevector? value)
        (flvector? value)
        (fxvector? value)))

  (export literal? make-literal literal-value)
  (define-record-type literal
    [parent ast]
    [fields value]
    [protocol (lambda (new)
                (lambda (source-object value)
                  (if (literal-value? value)
                      ((new source-object) value)
                      (assertion-violationf 'make-literal "expected literal-value? but got ~s" value))))])

  (export variable? make-variable variable-identifier variable-type)
  (define-record-type variable
    [parent ast]
    [fields identifier type]
    [protocol (lambda (new)
                (lambda (source-object identifier type)
                  (unless (symbol? identifier) (assertion-violationf 'make-variable "expected symbol? but got ~s" identifier))
                  (unless (type? type) (assertion-violationf 'make-variable "expected type? but got ~s" type))
                  ((new source-object) identifier type)))])

  (export type-of∘)
  (define (type-of∘ expression type state)
    (meta-cond [(zero? (optimize-level))
                  (assert (state? state))
                  (assert (ast? expression))
                  (assert (type? type))])
    (cond [(literal? expression)  (unify type (literal-value expression) state)]
          [(variable? expression) (unify type (variable-type expression) state)]
          [else (meta-cond [(zero? (optimize-level)) (dbg expression)])
                (assert #f)]))

  (define (source-object=? a b)
    (assert (source-object? a))
    (assert (source-object? b))
    (and
      (equal? (source-object-bfp a) (source-object-bfp b))
      (equal? (source-object-efp a) (source-object-efp b))
      (equal? (source-object-column a) (source-object-column b))
      (equal? (source-object-line a) (source-object-line b))
      (equal? (source-file-descriptor-path (source-object-sfd a))
              (source-file-descriptor-path (source-object-sfd b)))
      (equal? (source-file-descriptor-checksum (source-object-sfd a))
              (source-file-descriptor-checksum (source-object-sfd b)))))

  (record-writer (record-type-descriptor existential)
    (lambda (r textual-output-port wr)
      (cond [(existential-name r) =>
              (lambda (name)
                (put-string textual-output-port "#[∃ ")
                (wr name textual-output-port)
                (put-char textual-output-port #\]))]
            [else (put-string textual-output-port "#∃")])))

  (record-type-equal-procedure (record-type-descriptor existential)
    (lambda (a b #:e?) (eq? a b)))

  (record-writer (record-type-descriptor variable)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[ast:variable ")
      (wr (variable-identifier r) textual-output-port)
      (put-string textual-output-port " : ")
      (wr (variable-type r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-writer (record-type-descriptor literal)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[ast:literal ")
      (wr (literal-value r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-equal-procedure (record-type-descriptor literal)
    (lambda (a b e?) (and (source-object=? (ast-source-object a) (ast-source-object b))
                          (e? (literal-value a) (literal-value b))))))
