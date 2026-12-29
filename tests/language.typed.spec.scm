#!chezscheme

(import (chezscheme)
        (language typed)
        (language typed core)
        (tests generator)
        (dbg))

(define (type-check obj)
  (compile
    `(let ()
      (import-only (chezscheme) (language typed))
      ,obj)))

(define gen:so
  (let*  ([gen:path (gen:string 5)]
          [gen:bfp (gen:fixnum 0 1000)]
          [gen:efp (let ([gen:n (gen:fixnum 1 1000)]) (lambda () (+ (gen:bfp) (gen:n))))])
    (lambda () (make-source-object (source-file-descriptor (gen:path) 0) (gen:bfp) (gen:efp)))))

(define ann
  (case-lambda
    [(so obj) (make-annotation obj so obj)]
    [(so obj stripped-obj) (make-annotation obj so stripped-obj)]))

(let ([so (force gen:so)])
  (guard (e [(type-condition? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "~a does not inhabit"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) 3.14)))]
            [else (raise e)])
    (type-check `(: Int ,(ann so 3.14)))
    (assert #f)))

(let ([x (force (gen:string 5))])
  (assert (equal? (type-check `(: String ,x)) x)))

(assert (equal? (type-check '(: Bool #t)) #t))
(assert (equal? (type-check '(: Bool #f)) #f))
(assert (equal? (type-check '(: Char #\t)) #\t))
(assert (equal? (type-check '(: #!eof #!eof)) #!eof))

(assert (equal? (type-check '(: '() '())) '()))

(let ([so (force gen:so)])
  (guard (e [(syntax-violation? e)
              (assert (string=? (condition-who e) "type checker"))
              (assert (string=? (condition-message e) "unknown literal"))
              (assert (not (syntax-violation-subform e)))
              (let ([a (syntax->annotation (syntax-violation-form e))])
                (assert (equal? (annotation-source a) so))
                (assert (equal? (annotation-stripped a) '())))]
            [else (raise e)])
    (type-check `(: Int ,(ann so '())))
    (assert #f)))
