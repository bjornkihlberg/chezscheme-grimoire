#!chezscheme

(import (chezscheme)
        (hash-map))

(assert (hash-map? hash-map-empty))
(assert (hash-map-empty? hash-map-empty))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-empty?))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-empty? 87)
  (assert #f))
