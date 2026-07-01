#!chezscheme

(import (chezscheme)
        (match)
        (stream)
        (dbg))

(assert (equal? (match (list 1 2 3) [`(,x ,@_) x]) 1))

(assert (equal? (match (list 1 2 3) [`(,_ ,@xs) xs]) (list 2 3)))

(assert (equal? (match '() ['() 3.14]) 3.14))
(assert (equal? (match '() [`() 3.14]) 3.14))

(assert (equal? (match '() [`(,@xs) 99.2]) 99.2))

(assert (equal? (match '(4 . 5) [`(,x . ,y) (+ x y)]) 9))

(assert (equal? (match 7 [6 1337]) (void)))

(assert (equal? (match 7) (void)))

(assert (equal? (match 7 [(+ 6 1) 1337]) 1337))

(assert
  (equal?
    (match (list 1 2 3 4)
      [`(2 ,@_) 'huey]
      [(-> length 3) 'nay]
      [(-> length 4) 'dewey]
      [`(,_ ,(-> even? #t)) 'louie])
    'dewey))

(assert (equal?
          (match 7
            [(@ (-> odd? #t) (-> positive? #t) x) (add1 x)])
          8))

(assert (equal?
          (match 7
            [(@ (-> odd? #t) (-> positive? #f) x) (add1 x)])
          (void)))

(assert (equal?
          (match 7
            [(@ (-> even? #f) (-> positive? #t) x) (add1 x)])
          8))

(assert (equal?
          (match 7
            [(@ (-> odd? #f) (-> positive? #t) x) (add1 x)])
          (void)))

(assert (equal?
          (match 7
            [x (? (even? x) x) (? #t (* x 11))]
            [(@ (-> odd? #f) (-> positive? #t) x) (add1 x)])
          77))

(assert (equal? (match (stream) [(stream) 66])
        66))

(assert (equal? (match (stream 1 2 3) [(stream) 66])
        (void)))

(assert (equal? (match (stream 76) [(stream x) (add1 x)])
        77))

(assert (equal? (match (stream 76) [(stream x y) (add1 x)])
        (void)))

(assert (equal? (match (stream 76) [(stream 76) 'yay])
        'yay))

(assert (equal? (match (stream 76) [(stream 77) 'yay])
        (void)))

(assert (equal? (match (stream 76 3) [(stream x y) (+ x y)])
        79))

(assert (equal? (match (stream 76 3 2 1) [(stream x . y) (stream->list y)])
        '(3 2 1)))

(assert (equal? (match (stream 76 1 2 3) [(stream x _ . _) (add1 x)])
        77))

(assert (equal? (match (stream 76) [(stream x . _) (add1 x)])
        77))

(assert (equal? (match (stream 76) [(stream x y . _) (add1 x)])
        (void)))

(assert (equal? (match 5 [(? odd? x) (add1 x)])
        6))

(assert (equal? (match 6 [(? odd? x) (add1 x)])
        (void)))
