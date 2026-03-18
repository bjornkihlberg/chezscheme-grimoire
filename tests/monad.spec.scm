#!chezscheme

(import (chezscheme)
        (monad)
        (dbg))

(define none '#(none))
(define (option:>>= f mx) (if (eq? mx none) mx (f mx)))

(define (list:>>= f xs)
  (apply append (map f xs)))

(define-syntax stream
  (syntax-rules ()
    [(_) (lambda () '())]
    [(_ e e* ...) (delay (cons e (stream e* ...)))]))

(define (stream:>>= f xs)
  (let outer-loop ([xs xs])
    (delay
      (if (null? (xs))
          (xs)
          (let inner-loop ([ys (f (car (xs)))])
            (if (null? (ys))
                ((outer-loop (cdr (xs))))
                (cons (car (ys)) (delay (inner-loop (cdr (ys)))))))))))

(define (stream->list xs)
  (let loop ([acc '()] [xs xs])
    (if (null? (xs))
        (reverse acc)
        (loop (cons (car (xs)) acc) (cdr (xs))))))

(assert (equal? (list 1 2 3) (stream->list (stream 1 2 3))))
(assert
  (equal? '((1 . 2) (1 . 0) (2 . 3) (2 . 1) (3 . 4) (3 . 2))
    (stream->list (stream:>>= (lambda (x) (stream (cons x (add1 x)) (cons x (sub1 x)))) (stream 1 2 3)))))

(assert (equal? (monad option:>>= (<- x 4) (<- y 3) (+ x y)) 7))
(assert (equal? (monad option:>>= (<- x 4) (<- y none) (+ x y)) none))
(assert (equal? (monad option:>>= (<- x none) (<- y none) (+ x y)) none))
(assert (equal? (monad option:>>= (<- x none) (<- y 3) (+ x y)) none))

(assert
  (equal? (list (* 1 5) (* 1 7) (* 3 5) (* 3 7))
    (monad list:>>=
      (<- x (list 1 2 3))
      (<- y (list 5 6 7))
      (if (even? x) (list) (list (void)))
      (if (even? y) (list) (list (void)))
      (list (* x y)))))

(assert
  (equal? (list (* 1 5) (* 1 7) (* 3 5) (* 3 7))
    (stream->list
      (monad stream:>>=
        (<- x (stream 1 2 3))
        (let* [y 5] [ys (delay (cons y (stream 6 7)))])
        (<- y ys)
        (if (even? x) (stream) (stream (void)))
        (if (even? y) (stream) (stream (void)))
        (stream (* x y))))))

(assert
  (equal? 55
    (monad (lambda (x) x)
      (let loop [i 1] [acc 0])
      (if (<= i 10)
          (loop (add1 i) (+ acc i))
          acc))))

(define env (environment '(monad)))

(guard (e [(syntax-violation? e)
            (assert (eq? (syntax->datum (syntax-violation-form e)) '<-))
            (assert (equal? (condition-message e) "misplaced aux keyword"))]
          [else (raise e)])
  (eval '<- env))
