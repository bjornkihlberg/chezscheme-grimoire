#!chezscheme

(library (relation)
  (export)

  (import (chezscheme))

  (export make-var var?)
  (define-record-type var
    [fields name]
    [protocol (lambda (new)
                (case-lambda
                  [() (new #f)]
                  [(id) (new id)]))])

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b #:e?) (eq? a b)))

  (record-writer (record-type-descriptor var)
    (lambda (r textual-output-port wr)
      (cond [(var-name r) => (lambda (name) (put-string textual-output-port "#[var ")
                                            (wr name textual-output-port)
                                            (put-char textual-output-port #\]))]
            [else (put-string textual-output-port "#<var>")]))))
