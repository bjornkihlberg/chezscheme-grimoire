#!chezscheme

(library (relation)
  (export)

  (import (chezscheme))

  (export make-var var?)
  (define-record-type var
    [fields name])

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b #:e?) (eq? a b)))

  (record-writer (record-type-descriptor var)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[var ")
      (wr (var-name r) textual-output-port)
      (put-char textual-output-port #\]))))
