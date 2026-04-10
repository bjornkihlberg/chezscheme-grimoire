#!chezscheme

(library (logic types)
  (export make-type
          type?
          type-identifier
          type-o)

  (import (chezscheme)
          (stream)
          (hash-set)
          (propagator)
          (amb)
          (only (utilities) ~~>)
          (dbg))

  (define-record-type type
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (assert (symbol? identifier))
                  (new identifier)))])

  (define (type-o t)
    (if (cell? t)
        (add-observer! t (lambda () (type-o (cell-state t))))
        (unless (type? t) (amb))))

  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (symbol=? (type-identifier a) (type-identifier b))))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (symbol-hash (type-identifier r))))

  (record-writer (record-type-descriptor type)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[type ")
      (wr (type-identifier r) textual-output-port)
      (put-char textual-output-port #\]))))
