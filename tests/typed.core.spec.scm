#!chezscheme

(import (chezscheme)
        (typed core)
        (static-analysis type-checker simple)
        (dbg))

(print-gensym 'pretty)

(parameterize ([local-variable-scope '()])
  (assert (not (lookup-local #'#:x))))

(let ([x #'#:x]
      [t0 (make-skolem-type)]
      [t1 (make-skolem-type)])
  (parameterize ([local-variable-scope `([,x . ,t0] [,x . ,t1])])
    (assert (not (lookup-local #'#:x)))
    (assert (eq? (lookup-local x) t0))))

(let ([e #'#:e])
  (guard (e [else (assert (type-condition? e))
                  (assert (syntax-violation? e))
                  (assert (who-condition? e))
                  (assert (message-condition? e))
                  (assert (irritants-condition? e))
                  (assert (format-condition? e))])
    (raise (type-error e "hey ~a lets ~a ~s" "ho" "go"))
    (assert #f)))

(guard (e [else (assert (assertion-violation? e))
                (assert (eq? (condition-who e) 'write-type))
                (assert (string=? (condition-message e)
                                  "expected (or (type? obj) (row? obj)) but got ~s"))
                (assert (equal? (condition-irritants e)
                                (list even?)))])
  (write-type even?))

(parameterize ([meta-types-counter 0])
  (assert (equal? (write-type (make-meta-type))
                  "#[meta-type #:mt-0]"))
  (assert (equal? (write-type (make-skolem-type))
                  "#[skolem-type #:st-1]"))
  (assert (equal? (write-type (make-meta-row))
                  "#[meta-row #:mr-2]"))
  (assert (equal? (write-type (make-skolem-row))
                  "#[skolem-row #:sr-3]")))

(assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"] [z . #f]) #f))
                "#<type-row {x: 5} {y: \"hello\"} {z: #f}>"))

(parameterize ([meta-types-counter 0])
  (assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"]) (make-meta-row)))
                  "#<type-row {x: 5} {y: \"hello\"} | #:mr-0>"))
  (assert (equal? (write-type (make-type-row '([x . 5] [y . "hello"]) (make-skolem-row)))
                  "#<type-row {x: 5} {y: \"hello\"} | #:sr-1>")))
