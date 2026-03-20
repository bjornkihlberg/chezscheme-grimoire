#!chezscheme

(import (chezscheme)
        (hash-map)
        (dbg))

(assert (hash-map? (hash-map-empty)))
(assert (hash-map-empty? (hash-map-empty)))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-empty?))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-empty? 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("yo")))]
          [else (raise e)])
  (hash-map-insert 1 87 "yo")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-lookup))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-lookup "huey" "louie")
  (assert #f))

(assert (equal? (hash-map-lookup 'a (hash-map-insert 'a 1 (hash-map-empty))) '(a . 1)))
(assert (equal? (hash-map-lookup 'b (hash-map-insert 'b 1 (hash-map-empty))) '(b . 1)))
(assert (equal? (hash-map-lookup 'c (hash-map-insert 'c 1 (hash-map-empty))) '(c . 1)))
(assert (equal? (hash-map-lookup 'd (hash-map-insert 'd 1 (hash-map-empty))) '(d . 1)))
(assert (equal? (hash-map-lookup 'e (hash-map-insert 'e 1 (hash-map-empty))) '(e . 1)))
(assert (equal? (hash-map-lookup "huey" (hash-map-insert "huey" 1 (hash-map-empty))) '("huey" . 1)))
(assert (equal? (hash-map-lookup "dewey" (hash-map-insert "dewey" 1 (hash-map-empty))) '("dewey" . 1)))
(assert (equal? (hash-map-lookup "louie" (hash-map-insert "louie" 1 (hash-map-empty))) '("louie" . 1)))
(assert (equal? (hash-map-lookup 1337 (hash-map-insert 1337 1 (hash-map-empty))) '(1337 . 1)))
(assert (equal? (hash-map-lookup 42 (hash-map-insert 42 1 (hash-map-empty))) '(42 . 1)))
(assert (equal? (hash-map-lookup #t (hash-map-insert #t 1 (hash-map-empty))) '(#t . 1)))
(assert (not (hash-map-lookup 'a (hash-map-empty))))
(assert (not (hash-map-lookup 'b (hash-map-insert 'a 1 (hash-map-empty)))))
(assert (not (hash-map-lookup "hello" (hash-map-insert 'a 1 (hash-map-empty)))))

(let ([hm (fold-left
            (lambda (hm k/v) (hash-map-insert (car k/v) (cdr k/v) hm))
            (hash-map-empty)
            '([a       . 1]
              [b       . 2]
              [a       . 8]
              ["huey"  . 3]
              ["dewey" . 4]
              ["louie" . 5]))])
  (assert (equal? (hash-map-lookup 'a hm) '(a . 8)))
  (assert (equal? (hash-map-lookup 'b hm) '(b . 2)))
  (assert (equal? (hash-map-lookup "huey" hm) '("huey" . 3)))
  (assert (equal? (hash-map-lookup "dewey" hm) '("dewey" . 4)))
  (assert (equal? (hash-map-lookup "louie" hm) '("louie" . 5)))
  (assert (not (hash-map-lookup 'c hm))))
