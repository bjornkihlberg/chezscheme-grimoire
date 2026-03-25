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

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-head))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-head))
            (assert (equal? (condition-message e) "argument ~s is not a stream pair"))
            (assert (equal? (car (condition-irritants e)) 42))]
          [else (raise e)])
  (stream-head 42)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-tail))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-tail))
            (assert (equal? (condition-message e) "argument ~s is not a stream pair"))
            (assert (equal? (car (condition-irritants e)) 42))]
          [else (raise e)])
  (stream-tail 42)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream->list))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream->list))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 42))]
          [else (raise e)])
  (stream->list 42)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-take))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-take))
            (assert (equal? (condition-message e) "argument n = ~s is not a nonnegative integer"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-take "hello" 55)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-take))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-take))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-take 3 "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-drop))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-drop))
            (assert (equal? (condition-message e) "argument n = ~s is not a nonnegative integer"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-drop "hello" 55)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-drop))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-drop))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-drop 3 "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-take-while))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-take-while))
            (assert (equal? (condition-message e) "argument predicate = ~s is not a 1-arity procedure"))
            (assert (equal? (car (condition-irritants e)) 3))]
          [else (raise e)])
  (stream-take-while 3 "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-take-while))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-take-while))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-take-while even? "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-drop-while))
            (assert (assertion-violation? e))
            (assert (equal? (condition-who e) 'stream-drop-while))
            (assert (equal? (condition-message e) "argument predicate = ~s is not a 1-arity procedure"))
            (assert (equal? (car (condition-irritants e)) 3))]
          [else (raise e)])
  (stream-drop-while 3 "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-drop-while))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) "hello"))]
          [else (raise e)])
  (stream-drop-while even? "hello")
  (assert #f))

(let ([f (lambda (x y z) x)])
  (guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-map))
              (assert (assertion-violation? e))
              (assert (equal? (condition-message e) "argument f = ~s is not a ~s-arity procedure"))
              (assert (eq? (car (condition-irritants e)) f))
              (assert (equal? (cadr (condition-irritants e)) 2))]
            [else (raise e)])
    (stream-map f (stream 1 2) (stream 3 4))
    (assert #f)))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-map))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) '(5)))]
          [else (raise e)])
  (stream-map (lambda (x y z) x) (stream 1 2) '(5) (stream 3 4))
  (assert #f))

(let ([f (lambda (x y z) x)])
  (guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-filter))
              (assert (assertion-violation? e))
              (assert (equal? (condition-message e) "argument f = ~s is not a 1-arity procedure"))
              (assert (eq? (car (condition-irritants e)) f))]
            [else (raise e)])
    (stream-filter f (stream 1 2))
    (assert #f)))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-filter))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) '(5)))]
          [else (raise e)])
  (stream-filter odd? '(5))
  (assert #f))

(let ([f (lambda (x y z) x)])
  (guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-fold-left))
              (assert (assertion-violation? e))
              (assert (equal? (condition-message e) "argument f = ~s is not a ~s-arity procedure"))
              (assert (eq? (car (condition-irritants e)) f))
              (assert (equal? (cadr (condition-irritants e)) 2))]
            [else (raise e)])
    (stream-fold-left f 77 (stream 1 2))
    (assert #f)))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-fold-left))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) '(5)))]
          [else (raise e)])
  (stream-fold-left (lambda (acc x) 42) 6 '(5))
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-append))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 31))]
          [else (raise e)])
  (stream-append 31)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-append))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 4))]
          [else (raise e)])
  (stream-append (stream 1 2 3) 4 (stream 5 6 7))
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-append))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 7))]
          [else (raise e)])
  (stream-append (stream 1 2 3) (stream 4 5 6) 7)
  (assert #f))

(let ([f (lambda () 5)])
  (guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-flat-map))
              (assert (assertion-violation? e))
              (assert (equal? (condition-message e) "argument f = ~s is not a 1-arity procedure"))
              (assert (equal? (car (condition-irritants e)) f))]
            [else (raise e)])
    (stream-flat-map f 4)
    (assert #f)))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-flat-map))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument xs = ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 4))]
          [else (raise e)])
  (stream-flat-map (lambda (x) 2) 4)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-interleave))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "expected stream? but got ~s"))
            (assert (equal? (car (condition-irritants e)) 2))]
          [else (raise e)])
  (stream-interleave 2 (stream))
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-interleave))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "expected stream? but got ~s"))
            (assert (equal? (car (condition-irritants e)) 7))]
          [else (raise e)])
  (stream-interleave (stream) 7)
  (assert #f))

(let ([f (lambda (x y z) 22)])
  (guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-for-each))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument f = ~s is not a ~s-arity procedure"))
            (assert (equal? (car (condition-irritants e)) f))
            (assert (equal? (cadr (condition-irritants e)) 2))]
          [else (raise e)])
  (stream-for-each f 6 7)
  (assert #f)))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'stream-for-each))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument ~s is not a stream"))
            (assert (equal? (car (condition-irritants e)) 6))]
          [else (raise e)])
  (stream-for-each (lambda (x y) 5) 6 7)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'textual-input-port->stream))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument tip = ~s is not a textual input port"))
            (assert (equal? (car (condition-irritants e)) 9))]
          [else (raise e)])
  (textual-input-port->stream 9)
  (assert #f))

(guard (e [(and (who-condition? e) (equal? (condition-who e) 'binary-input-port->stream))
            (assert (assertion-violation? e))
            (assert (equal? (condition-message e) "argument bip = ~s is not a binary input port"))
            (assert (equal? (car (condition-irritants e)) 9))]
          [else (raise e)])
  (binary-input-port->stream 9)
  (assert #f))

(let ([acc '()])
  (stream-for-each
    (lambda (x y) (set! acc (cons (cons x y) acc)))
    (stream 1 2 3)
    (stream 4 5))
  (assert (equal? acc '([2 . 5] [1 . 4]))))

(assert
  (equal?
    (stream->list (stream-append (stream "huey" "dewey" "louie")))
    '("huey" "dewey" "louie")))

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

(assert (equal? (stream->list (stream-interleave (stream 1 2 3 4 5 6 7) (stream 'a 'b 'c 'd) (stream "huey" "dewey" "louie")))
                '(1 a "huey" 2 b "dewey" 3 c "louie" 4 d 5 6 7)))

(assert (equal? (stream->list (stream-interleave (stream 'a 'b 'c 'd) (stream "huey" "dewey" "louie") (stream) (stream 1 2 3 4 5 6 7)))
                '(a "huey" 1 b "dewey" 2 c "louie" 3 d 4 5 6 7)))
