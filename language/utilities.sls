#!chezscheme

(library (language utilities)
  (export)

  (import (except (chezscheme) compile)
          (dbg))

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
    (unless (list? env) (assertion-violationf 'lookup "expected (list? env) but got ~s" env))
    (and (identifier? id) (assp (lambda (x) (free-identifier=? id x)) env)))

  (export make-expander expander? expander-macro)
  (define-record-type expander
    [fields macro]
    [protocol (lambda (new)
                (lambda (macro)
                  (contract (procedure? macro) macro)
                  (contract (= (procedure-arity-mask macro) #b1000)
                            (procedure-arity-mask macro))
                  (new macro)))])

  (export compile)
  (define (compile obj env local-env %null %app %var %vec %lit)
    (syntax-case obj ()
      [(e e* ... . es)
        (cond [(let ([m (lookup #'e env)]) (and (pair? m) (expander? (cdr m)) (cdr m))) =>
                (lambda (m) ((expander-macro m) obj env local-env))]
              [else (%app obj env local-env)])]
      [() (%null obj env local-env)]
      [#(_ ...) (%vec obj env local-env)]
      [_
        (if (identifier? obj)
            (cond [(lookup obj local-env) =>
                    (lambda (obj/value) (%var obj (cdr obj/value) env local-env))]
                  [(lookup obj env) =>
                    (lambda (obj/value)
                      (let ([value (cdr obj/value)])
                        (if (expander? value)
                            ((expander-macro value) obj env local-env)
                            (%var obj value env local-env))))]
                  [else (syntax-error obj "unbound identifier")])
            (%lit obj env local-env))])))
