#!chezscheme

(import (chezscheme)
        (match))

(assert (equal? (match (list 1 2 3) [`(,x ,@_) x]) 1))

(assert (equal? (match (list 1 2 3) [`(,_ ,@xs) xs]) (list 2 3)))

(assert (equal? (match 4 [(x (add1 x) 5) x]) 4))
(assert (equal? (match 4 [(x (add1 x) y) y]) 5))

(assert (equal? (match '() ['() 3.14]) 3.14))
(assert (equal? (match '() [`() 3.14]) 3.14))

(assert (equal? (match '() [`(,@xs) 99.2]) 99.2))

(assert (equal? (match '(4 . 5) [`(,x . ,y) (+ x y)]) 9))

(assert (equal? (match 7 [(x (add1 x) y) (cons x y)]) '(7 . 8)))

(assert
  (equal?
    (match (list 1 2 3 4)
      [`(2 ,@_) 'huey]
      [(x (even? (length x)) #t) 'dewey]
      [`(,_ ,(x (even? x) #t)) 'louie])
    'dewey))

(assert (equal? (match 7 [6 1337]) (void)))
