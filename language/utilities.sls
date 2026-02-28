#!chezscheme

(library (language utilities)
  (export)

  (import (except (chezscheme) compile))

  (export ensure-unique-identifiers)
  (define (ensure-unique-identifiers ids)
    (unless (null? ids)
      (unless (identifier? (car ids)) (syntax-error (car ids) "expected identifier but got"))
      (for-each (lambda (id)
                  (unless (identifier? id) (syntax-error id "expected identifier but got"))
                  (when (free-identifier=? (car ids) id) (syntax-error id "expected unique identifiers but found duplicate")))
                (cdr ids))
      (ensure-unique-identifiers (cdr ids))))

  (export lookup)
  (define (lookup id env)
    (unless (identifier? id) (assertion-violationf 'lookup "expected (identifier? id) but got ~s" id))
    (unless (list? env) (assertion-violationf 'lookup "expected (list? env) but got ~s" env))
    (cond [(assp (lambda (x) (free-identifier=? id x)) env) => cdr]
          [else #f]))

  (export make-expander expander? expander-macro)
  (define-record-type expander
    [fields macro])

  (export compile)
  (define (compile obj env state %null %app %var %vec %lit)
    (syntax-case obj ()
      [(e e* ... . es)
        (cond [(and (identifier? #'e) (let ([m (lookup #'e env)]) (and (expander? m) m))) =>
                (lambda (m) ((expander-macro m) obj env state))]
              [else (%app obj env state)])]
      [() (%null obj env state)]
      [#(_ ...) (%vec obj env state)]
      [_
        (if (identifier? obj)
            (cond [(lookup obj env) =>
                    (lambda (m)
                      (if (expander? m)
                          ((expander-macro m) obj env state)
                          (%var obj env state)))]
                  [else (syntax-error obj "unbound identifier")])
            (%lit obj env state))])))
