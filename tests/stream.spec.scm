#!chezscheme

(import (chezscheme)
        (stream)
        (monad)
        (dbg))

(assert (equal? (stream-pair? (stream 1 2 3 4)) #t))
(assert (equal? (stream-pair? (stream)) #f))
(assert (equal? (stream-null? (stream 1 2 3 4)) #f))
(assert (equal? (stream-null? (stream 1 2 3 4)) #f))
(assert (equal? (stream-null? (stream)) #t))
(assert (equal? (stream-null? 5) #f))
(assert (equal? (stream-head (stream #\a)) #\a))
(assert (equal? (stream->list (stream)) '()))
(assert (equal? (stream->list (stream 1 2 3 4 5)) '(1 2 3 4 5)))
(assert (equal? (stream->list (stream-tail (stream "hey"))) '()))

(guard (e [(assertion-violation? e)
            (assert (equal? (condition-who e) 'stream-head))
            (assert (equal? (condition-message e) "argument ~s is not a stream pair"))
            (assert (equal? (car (condition-irritants e)) 42))]
          [else (raise e)])
  (stream-head 42))

(assert
  (equal?
    (stream->list (stream-tail (stream "huey" "dewey" "louie")))
    '("dewey" "louie")))

(assert
  (equal?
    (stream->list (stream-cons* "huey" (stream "dewey" "louie")))
    '("huey" "dewey" "louie")))

(assert (equal? (stream->list (stream-take 3 (stream 1 2 3 4 5 6 7))) '(1 2 3)))
(assert (equal? (stream->list (stream-take 0 (stream 1 2 3 4 5 6 7))) '()))
(assert (equal? (stream->list (stream-take 2 (stream))) '()))

(assert
  (equal?
    (stream->list (stream-take 10 (stream 1 2 3 4 5 6 7)))
    '(1 2 3 4 5 6 7)))

(assert
  (equal?
    (stream->list (stream-drop 2 (stream 1 2 3 4 5 6 7)))
    '(3 4 5 6 7)))

(assert
  (equal?
    (stream->list (stream-drop 0 (stream 1 2 3 4 5 6 7)))
    '(1 2 3 4 5 6 7)))

(assert (equal? (stream->list (stream-drop 7 (stream 1 2 3 4 5 6 7))) '()))
(assert (equal? (stream->list (stream-drop 11 (stream 1 2 3 4 5 6 7))) '()))
(assert (equal? (stream->list (stream-take-while even? (stream 2 4 6 7 8 9))) '(2 4 6)))
(assert (equal? (stream->list (stream-take-while even? (stream 1 2 4 6 7 8 9))) '()))

(assert
  (equal?
    (stream->list (stream-take-while fixnum? (stream 1 2 4 6 7 8 9)))
    '(1 2 4 6 7 8 9)))

(assert (equal? (stream->list (stream-take-while string? (stream 1 2 4 6 7 8 9))) '()))
(assert (equal? (stream->list (stream-take-while fixnum? (stream))) '()))
(assert (equal? (stream->list (stream-take-while even? (stream 13 77 42))) '()))
(assert (equal? (stream->list (stream-take-while odd? (stream 13 77 42))) '(13 77)))
(assert (equal? (stream->list (stream-drop-while even? (stream 2 4 6 7 8 9))) '(7 8 9)))

(assert
  (equal?
    (stream->list (stream-drop-while odd? (stream 2 4 6 7 8 9)))
    '(2 4 6 7 8 9)))

(assert
  (equal?
    (stream->list (stream-drop-while string? (stream 2 4 6 7 8 9)))
    '(2 4 6 7 8 9)))

(assert (equal? (stream->list (stream-drop-while odd? (stream))) '()))

(assert
  (equal?
    (stream->list (stream-map add1 (stream 1 2 3 4 5)))
    '(2 3 4 5 6)))

(assert
  (equal?
    (stream->list (stream-map cons (stream 1 2 3) (stream #\a #\b #\c)))
    '([1 . #\a] [2 . #\b] [3 . #\c])))

(assert
  (equal?
    (stream->list (stream-map cons (stream 1 2) (stream #\a #\b #\c)))
    '([1 . #\a] [2 . #\b])))

(assert
  (equal?
    (stream->list (stream-map list (stream 1 2 3 4) (stream #\a #\b #\c #\d #\e) (stream #t #f)))
    '([1 #\a #t] [2 #\b #f])))

(assert
  (equal?
    (stream->list (stream-filter odd? (stream 1 2 3 4 5 6 7 8 9)))
    '(1 3 5 7 9)))

(assert
  (equal?
    (stream-fold-left (lambda (acc x) (cons x acc)) '() (stream 1 2 3 4 5))
    '(5 4 3 2 1)))

(assert
  (equal?
    (stream-fold-left (lambda (acc x y) (cons* x y acc)) '() (stream 1 2 3) (stream #\a #\b))
    '(2 #\b 1 #\a)))

(assert
  (equal?
    (stream->list (stream-append (stream 1 2 3) (stream 4 5 6) (stream 7 8)))
    '(1 2 3 4 5 6 7 8)))

(assert
  (equal?
    (stream->list (stream-join (stream (stream 1 2 3) (stream 4 5 6) (stream 7 8))))
    '(1 2 3 4 5 6 7 8)))

(assert
  (equal?
    (stream->list (stream-flat-map (lambda (x) (stream x "hey")) (stream 1 2 3)))
    '(1 "hey" 2 "hey" 3 "hey")))

(assert
  (equal?
    (stream->list (textual-input-port->stream (open-string-input-port "")))
    '()))

(assert
  (equal?
    (stream->list (textual-input-port->stream (open-string-input-port "abc")))
    '(#\a #\b #\c)))

(assert
  (equal?
    (stream->list (binary-input-port->stream (open-bytevector-input-port #vu8())))
    '()))

(assert
  (equal?
    (stream->list (binary-input-port->stream (open-bytevector-input-port #vu8(#xFF #x10 #x00))))
    '(255 16 0)))

(assert
  (equal?
    (stream->list
      (monad stream-flat-map
        (<- a (stream 1 2 3 4))
        (<- b (stream 1 2 3 4))
        (if (= a b) (stream) (stream (void)))
        (<- c (stream 1 2 3 4))
        (if (= (+ a b) c) (stream (void)) (stream))
        (stream `(= (+ ,a ,b) ,c))))
    '((= (+ 1 2) 3)
      (= (+ 1 3) 4)
      (= (+ 2 1) 3)
      (= (+ 3 1) 4))))
