#!chezscheme

(library (language utilities)
  (export ensure-unique-identifiers)

  (import (chezscheme))

  (meta define (ensure-unique-identifiers ids)
    (unless (null? ids)
      (unless (identifier? (car ids)) (syntax-error (car ids) "expected identifier but got"))
      (for-each (lambda (id)
                  (unless (identifier? id) (syntax-error id "expected identifier but got"))
                  (when (free-identifier=? (car ids) id) (syntax-error id "expected unique identifiers but found duplicate")))
                (cdr ids))
      (ensure-unique-identifiers (cdr ids)))))
