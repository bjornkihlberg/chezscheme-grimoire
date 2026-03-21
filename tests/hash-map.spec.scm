#!chezscheme

(import (chezscheme)
        (hash-map)
        (dbg))

(assert (hash-map? hash-map-empty))
(assert (hash-map-empty? hash-map-empty))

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
  (hash-map-insert "yo" 1 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '(1)))]
          [else (raise e)])
  (hash-map-insert hash-map-empty 1 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-insert hash-map-empty (cons 1 2) 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-lookup))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-lookup "huey" "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("dewey")))]
          [else (raise e)])
  (hash-map-delete "huey" "dewey")
  (assert #f))

(assert (hash-map-empty? (hash-map-insert hash-map-empty)))
