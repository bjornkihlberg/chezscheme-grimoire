#!chezscheme

(library (proof-check core)
  (export define/proof-check
          proof-checking
          make-proof-condition
          proof-condition?
          make-dynamic-input
          dynamic-input?
          dynamic-input-name)

  (import (chezscheme)
          (dbg))

  (define proof-checking (make-parameter #f))

  (define-condition-type &proof &condition make-proof-condition proof-condition?)

  (define-record-type dynamic-input
    [fields name])

  (define-syntax (define/proof-check code)
    (syntax-case code ()
      [(_ (f . args) axiom-expression body body* ...)
        (if (= (optimize-level) 0)
            #'(define (f . args)
                (if (proof-checking)
                    axiom-expression
                    (let () body body* ...)))
            #'(define (f . args) body body* ...))]))

  (record-writer (record-type-descriptor dynamic-input)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[dynamic-input ")
      (wr (dynamic-input-name r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-equal-procedure (record-type-descriptor dynamic-input)
    (lambda (a b e?)
      (e? (dynamic-input-name a)
          (dynamic-input-name b)))))
