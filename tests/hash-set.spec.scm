#!chezscheme

(import (chezscheme)
        (hash-set)
        (tests generator)
        (dbg))

(assert (hash-set? (hash-set)))
(assert (zero? (hash-set-size (hash-set))))
(assert (string=? (format #f "~s" (hash-set)) "#[hash-set 0]"))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set->vector))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (hash-set->vector "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set->list))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (hash-set->list "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-insert))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-set-insert 87 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-delete))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-set-delete 87 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-contains?))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(#f)))]
          [else (raise e)])
  (hash-set-contains? #f 44)
  (assert #f))
