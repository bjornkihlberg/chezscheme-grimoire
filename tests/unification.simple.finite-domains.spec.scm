#!chezscheme

(import (chezscheme)
        (unification simple finite-domains)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) '==))
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '(33)))]
          [else (raise e)])
  ((== "hello" 40) 33)
  (assert #f))

(define env (environment '(unification simple finite-domains)))

(guard (e [(syntax-violation? e)
            (assert (string=? (condition-message e)
                              "expected identifier? but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            2))]
          [else (raise e)])
  (eval '(run* 2 success) env)
  (assert #f))

(assert (equal? (run* q (== q 4)) '(4)))

(assert (equal? (run* q
                  (conde
                    [(== q 3)]
                    [(== q 0) (== 2 0)]
                    [(== q 1)]))
                '(3 1)))

(assert (equal? (run* q (conde [(== q 1)]))
                '(1)))

(assert (equal? (run* q
                  (fresh (a b)
                    (== a b)
                    (== q a)
                    (== 50 b)))
                '(50)))

(assert (equal? (run* q
                  (== 44 q)
                  success)
                '(44)))

(assert (equal? (run* q
                  (== 44 q)
                  failure)
                '()))

(assert (equal? (run* q
                  (in `(,q . 4) '(3 . 4) '(2 . 2) '(1 . 4)))
                '(1 3)))

(assert (equal? (run* q
                  (in `(,q . 5) '(3 . 4) '(2 . 2) '(1 . 4)))
                '()))

(assert (equal? (run* q
                  (in `(1 . 4) '(3 . 4) '(2 . 2) '(1 . 4))
                  (== q 1337))
                '(1337)))

(assert (equal? (run* q
                  (in `(1 . 5) '(3 . 4) '(2 . 2) '(1 . 4)))
                '()))

(assert (equal? (run* q
                  (in q '(3 . 4) '(2 . 2) '(1 . 4)))
                '((1 . 4) (2 . 2) (3 . 4))))

(assert (equal? (run* q
                  (in q 3))
                '(3)))

(assert (equal? (run* q
                  (in q)
                  (== q 2))
                '()))

(assert (equal? (run* q
                  (fresh (a b)
                    (in q a b)
                    (== a 3)
                    (== b 2)))
                '(2 3)))

(assert (equal? (run* q
                  (in q 1 2 3)
                  (in q 2 3 4))
                '(3 2)))

(assert (equal? (run* q
                  (in q 1 2 3)
                  (in q 'a 'b 'c))
                '()))
