#!chezscheme

(library (system-f)
  (export)

  (import (chezscheme))

  (export make-existential existential?)
  (define-record-type existential
    [fields name])

  (record-writer (record-type-descriptor existential)
    (lambda (r textual-output-port wr)
      (cond [(existential-name r) =>
              (lambda (name)
                (put-string textual-output-port "#[∃ ")
                (wr name textual-output-port)
                (put-char textual-output-port #\]))]
            [else (put-string textual-output-port "#∃")])))

  (record-type-equal-procedure (record-type-descriptor existential)
    (lambda (a b #:e?) (eq? a b))))
