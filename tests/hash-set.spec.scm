#!chezscheme

(import (chezscheme)
        (hash-set)
        (tests generator)
        (dbg))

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

(assert (hash-set? (hash-set)))
(assert (zero? (hash-set-size (hash-set))))
(assert (string=? (format #f "~s" (hash-set)) "#[hash-set 0]"))

(define (gen:value)
  ((gen:one-of
      gen:char
      (gen:string (random 10))
      (gen:fixnum -10000000 10000000)
      (gen:flonum -10000000.0 10000000.0)
      (gen:list-of (random 5) gen:value))))

(random-seed 1234567)

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 10 (fx1- i)])
      ((fxzero? i))
    (let-values ([(item-a item-b) (apply values (force (gen:list-of-unique 2 gen:value)))])
      (let ([hs (hash-set item-a)])
        (assert (hash-set? hs))
        (assert (= (hash-set-size hs) 1))
        (assert (hash-set-contains? hs item-a))
        (assert (not (hash-set-contains? hs item-b)))))))
