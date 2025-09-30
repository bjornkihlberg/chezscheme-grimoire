#!chezscheme

(import (chezscheme)
        (amb))

(assert
  (equal?
    (let ([x (amb 1 2 3)]
          [y (amb 4 5 6)])
      (unless (and (even? x) (odd? y)) (amb))
      (cons x y))
    (cons 2 5)))

(amb-backtrack-point #f)

(assert
  (equal?
    (guard (e [(amb-condition? e) 'yay]
              [else (raise e)])
      (let ([x (amb 1 2 3)]
            [y (amb 4 5 6)])
        (unless (string? x) (amb))
        (cons x y)))
    'yay))
