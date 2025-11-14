#!chezscheme

(library (system-f)
  (export ast?
          ast-source-object)

  (import (chezscheme))

  (export make-existential existential?)
  (define-record-type existential
    [fields name])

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
                  (unless (literal-value? value) (assertion-violationf 'make-literal "expected literal-value? but got ~s" value))
                  ((new source-object) value)))])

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

  (record-writer (record-type-descriptor literal)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[literal ")
      (wr (literal-value r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-equal-procedure (record-type-descriptor literal)
    (lambda (a b e?) (and (source-object=? (ast-source-object a) (ast-source-object b))
                          (e? (literal-value a) (literal-value b))))))
