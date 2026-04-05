#!chezscheme

(import (chezscheme)
        (hash-set)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'in!))
            (assert (equal? (condition-message e) "expected (cell? cell) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (in! "hello" 3)
  (assert #f))

(assert (unbound? (cell-state (make-cell 'c))))
(assert (string=? (format #f "~s" (make-cell 'c))
                  "#[cell c:1 unbound]"))

(let ([c (make-cell 'c)])
  (in! c 1 2 3)
  (assert (hash-set? (cell-state c)))
  (assert (= (hash-set-size (cell-state c)) 3))
  (assert (hash-set-contains? (cell-state c) 1))
  (assert (hash-set-contains? (cell-state c) 2))
  (assert (hash-set-contains? (cell-state c) 3))
  (assert (not (hash-set-contains? (cell-state c) 4)))
  (assert (string=? (format #f "~s" c)
                    "#[cell c:2 { 2 3 1 }]"))
  (let ([x (make-cell 'c)])
    (in! x 1 2 3)
    (assert (= (equal-hash c) (equal-hash c)))
    (assert (not (= (equal-hash c) (equal-hash x))))))
