#!chezscheme

(import (chezscheme)
        (amb)
        (dbg))

(assert (equal? (current-amb-generation) 0))

(assert
  (equal?
    (let ([x (amb 1 2 3)]
          [y (amb 4 5 6)])
      (unless (and (even? x) (odd? y)) (amb))
      (cons x y))
    (cons 2 5)))

(cut!)

(assert
  (equal?
    (guard (e [(amb-condition? e) 'yay]
              [else (raise e)])
      (let ([x (amb 1 2 3)]
            [y (amb 4 5 6)])
        (unless (string? x) (amb))
        (cons x y)))
    'yay))

(cut!)

(let ([n 0])
  (assert (zero? n))
  (let ([s (amb "huey" "dewey" "louie" #f)])
    (on-backtrack! (lambda () (set! n s)))
    (when s
      (amb)))
    (assert (equal? n "louie")))
