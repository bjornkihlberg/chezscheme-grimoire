#!chezscheme

(import (chezscheme)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'add-observer!))
            (assert (equal? (condition-message e) "expected (cell? cell) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (add-observer! "hello" 'yo 42)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'add-observer!))
            (assert (equal? (condition-message e) "expected (procedure? observer) but got ~s"))
            (assert (equal? (condition-irritants e) '(42)))]
          [else (raise e)])
  (add-observer! (make-cell 'c) "huey" 42)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'add-observer!))
            (assert (equal? (condition-message e) "expected (= (procedure-arity-mask observer) #b1) but got ~a"))
            (assert (equal? (condition-irritants e) '("#b100")))]
          [else (raise e)])
  (add-observer! (make-cell 'c) 1337 eq?)
  (assert #f))

(let ([c (make-cell 'c)])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'add-observer!))
            (assert (equal? (condition-message e) "new observer on existing key ~s for cell ~s"))
            (assert (equal? (condition-irritants e) (list 1337 c)))]
          [else (raise e)])
  (add-observer! c 1337 assert-unreachable)
  (add-observer! c 1337 (lambda () (assert #f)))
  (assert #f)))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'make-cell))
            (assert (equal? (condition-message e) "expected (symbol? identifier) but got ~s"))
            (assert (equal? (condition-irritants e) '("c")))]
          [else (raise e)])
  (make-cell "c" eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'make-cell))
            (assert (equal? (condition-message e) "expected (procedure? inbox) but got ~s"))
            (assert (equal? (condition-irritants e) '(55)))]
          [else (raise e)])
  (make-cell 'c 55)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'make-cell))
            (assert (equal? (condition-message e) "expected (= (procedure-arity-mask inbox) #b100) but got ~a"))
            (assert (equal? (condition-irritants e) '("#b10")))]
          [else (raise e)])
  (make-cell 'c add1)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'send-message!))
            (assert (equal? (condition-message e) "expected (cell? cell) but got ~s"))
            (assert (equal? (condition-irritants e) '(c)))]
          [else (raise e)])
  (send-message! 'c add1)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'generic-inbox))
            (assert (equal? (condition-message e) "expected message to be generic-update-message? or generic-finalization-message? but got ~s"))
            (assert (equal? (condition-irritants e) '(55)))]
          [else (raise e)])
  (send-message! (make-cell 'c) 55)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-finalized?))
            (assert (equal? (condition-message e) "expected (cell? cell) but got ~s"))
            (assert (equal? (condition-irritants e) '("55")))]
          [else (raise e)])
  (cell-finalized? "55")
  (assert #f))

(assert (unbound? (cell-state (make-cell 'c))))
(assert (string=? (format #f "~s" (make-cell 'c))
                  "#[cell c #5 #:unbound]"))

(cut!)

(let ([c (make-cell 'c)])
  (define c-hash (equal-hash c))
  (assert (= c-hash (equal-hash c)))
  (assert (not (cell-finalized? c)))
  (send-message! c (make-generic-finalization-message 42))
  (assert (cell-finalized? c))
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #6 42]"))
  (send-message! c (make-generic-finalization-message 42))
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #6 42]"))
  (let ([x (make-cell 'c)])
    (send-message! x (make-generic-finalization-message 42))
    (assert (not (= (equal-hash c) (equal-hash x))))))

(guard (e [(amb-condition? e) (void)]
          [else (raise e)])
  (let ([c (make-cell 'c unification-inbox)])
    (send-message! c 13)
    (assert (= (cell-state c) 13))
    (send-message! c 12))
  (assert #f))

(let ([c (make-cell 'c unification-inbox)])
  (send-message! c (amb 1 2 3))
  (send-message! c (amb 2 3 4))
  (unless (odd? (cell-state c)) (amb))
  (assert (= (cell-state c) 3)))

(define (my-inbox state message)
  (cond [(unbound? state)
          (cond [(or (number? message) (string? message)) (make-finalization-response message)]
                [(or (eq? message 'number) (eq? message 'string)) (make-update-response message)]
                [else (assert #f)])]
        [(number? state)
          (cond [(number? message) (if (= state message) no-change-response contradiction-response)]
                [(or (string? message) (eq? message 'string)) contradiction-response]
                [(eq? message 'number) no-change-response]
                [else (assert #f)])]
        [(string? state)
          (cond [(string? message) (if (string=? state message) no-change-response contradiction-response)]
                [(or (number? message) (eq? message 'number)) contradiction-response]
                [(eq? message 'string) no-change-response]
                [else (assert #f)])]
        [(eq? state 'number)
          (cond [(number? message) (make-finalization-response message)]
                [(string? message) contradiction-response]
                [(eq? message 'number) no-change-response]
                [(eq? message 'string) contradiction-response]
                [else (assert #f)])]
        [(eq? state 'string)
          (cond [(string? message) (make-finalization-response message)]
                [(number? message) contradiction-response]
                [(eq? message 'number) contradiction-response]
                [(eq? message 'string) no-change-response]
                [else (assert #f)])]
        [else (assert #f)]))

(let ([c (make-cell 'c my-inbox)])
  (send-message! c 'number)
  (send-message! c (amb 2 3 4))
  (unless (even? (cell-state c)) (amb))
  (assert (= (cell-state c) 2)))

(let*  ([r (make-update-response 3)]
        [c (make-cell 'c (lambda (state message) (if (unbound? state) (make-finalization-response message) r)))])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'send-message!))
              (assert (equal? (condition-message e) "expected no-change or contradiction inbox response from finalized cell ~s but got ~s"))
              (assert (equal? (condition-irritants e) (list c r)))]
            [else (raise e)])
    (send-message! c 5)
    (assert (= (cell-state c) 5))
    (send-message! c 4)
    (assert #f)))

(let ([c (make-cell 'c (lambda (#:state #:message) 'hello))])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'send-message!))
              (assert (equal? (condition-message e) "unknown inbox response ~s from cell ~s"))
              (assert (equal? (condition-irritants e) (list 'hello c)))]
            [else (raise e)])
    (send-message! c (make-generic-finalization-message 5))
    (assert #f)))

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (send-message! x 'number)
  (send-message! y 'number)
  (add-observer! x 'y (lambda () (when (number? (cell-state x)) (send-message! y (add1 (cell-state x))))))
  (add-observer! y 'x (lambda () (when (number? (cell-state y)) (send-message! x (sub1 (cell-state y))))))
  (send-message! x 55)
  (assert (= (cell-state x) 55))
  (assert (= (cell-state y) 56)))

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (add-observer! x 'y (lambda () (send-message! y (cell-state x))))
  (add-observer! y 'x (lambda () (send-message! x (cell-state y))))
  (send-message! x 'string)
  (assert (symbol=? (cell-state x) 'string))
  (assert (symbol=? (cell-state y) 'string)))

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (send-message! x 98)
  (add-observer! x 'y (lambda () (when (number? (cell-state x)) (send-message! y (add1 (cell-state x))))))
  (add-observer! y 'x (lambda () (when (number? (cell-state y)) (send-message! x (sub1 (cell-state y))))))
  (assert (= (cell-state x) 98))
  (assert (= (cell-state y) 99)))

(let ([x (make-cell 'x)]
      [y (make-cell 'y)]
      [z (make-cell 'y)])
  (add-observer! x '+
    (lambda ()
      (cond [(fixnum? (cell-state y)) (send-message! z (make-generic-finalization-message (fx+ (cell-state x) (cell-state y))))]
            [(fixnum? (cell-state z)) (send-message! y (make-generic-finalization-message (fx- (cell-state z) (cell-state x))))])))
  (add-observer! y '+
    (lambda ()
      (cond [(fixnum? (cell-state x)) (send-message! z (make-generic-finalization-message (fx+ (cell-state x) (cell-state y))))]
            [(fixnum? (cell-state z)) (send-message! x (make-generic-finalization-message (fx- (cell-state z) (cell-state y))))])))
  (add-observer! z '+
    (lambda ()
      (cond [(fixnum? (cell-state x)) (send-message! y (make-generic-finalization-message (fx- (cell-state z) (cell-state x))))]
            [(fixnum? (cell-state y)) (send-message! x (make-generic-finalization-message (fx- (cell-state z) (cell-state y))))])))
  (assert (unbound? (cell-state x)))
  (assert (unbound? (cell-state y)))
  (assert (unbound? (cell-state z)))
  (send-message! z (make-generic-finalization-message 7))
  (assert (unbound? (cell-state x)))
  (assert (unbound? (cell-state y)))
  (assert (= (cell-state z) 7))
  (send-message! x (make-generic-finalization-message (amb 3 9)))
  (when (= (cell-state x) 3)
    (assert (= (cell-state x) 3))
    (assert (= (cell-state y) 4))
    (assert (= (cell-state z) 7))
    (amb))
  (assert (= (cell-state x) 9))
  (assert (= (cell-state y) -2))
  (assert (= (cell-state z) 7)))

(let ()
  (define (equal x y)
    (cond [(and (cell? x) (cell? y))
            (add-observer! x '= (lambda () (equal (cell-state x) y)))
            (add-observer! y '= (lambda () (equal (cell-state y) x)))]
          [(cell? x) (send-message! x y)]
          [(cell? y) (send-message! y x)]
          [else (unless (equal? x y) (amb))]))
  (define (parent-of x y)
    ((amb
      (lambda () (equal x 'A) ((amb (lambda () (equal y 'B)) (lambda () (equal y 'C)) (lambda () (equal y 'D)))))
      (lambda () (equal x 'E) ((amb (lambda () (equal y 'B)) (lambda () (equal y 'C)) (lambda () (equal y 'D)))))
      (lambda () (equal x 'D) ((amb (lambda () (equal y 'F)) (lambda () (equal y 'G)))))
      (lambda () (equal x 'H) ((amb (lambda () (equal y 'F)) (lambda () (equal y 'G))))))))
  (define (ancestor-of x y)
    ((amb
      (lambda () (parent-of x y))
      (lambda ()
        (let ([p (make-cell 'p unification-inbox)])
          (parent-of x p)
          (ancestor-of p y))))))
  (let ([x (make-cell 'x unification-inbox)]
        [xs '()])
    (cut!)
    (guard (e [(amb-condition? e) (void)]
              [else (raise e)])
      (ancestor-of 'A x)
      (set! xs (cons (cell-state x) xs))
      (amb)
      (assert #f))
    (for-each (lambda (x) (assert (memq x xs)))
              '(B C D F G))))

(let ()
  (define (equal-o x y)
    (cond [(and (cell? x) (cell? y))
            (add-observer! x '= (lambda () (equal-o (cell-state x) y)))
            (add-observer! y '= (lambda () (equal-o (cell-state y) x)))]
          [(cell? x) (send-message! x y)]
          [(cell? y) (send-message! y x)]
          [else (unless (equal? x y) (amb))]))
  (define (:-? facts x y)
    (cond [(and (cell? x) (cell? y))
            (equal-o x (car (call/amb<- (lambda (<-) (for-each <- (cell-state facts))))))
            (equal-o y (cdr (call/amb<- (lambda (<-) (for-each <- (cell-state facts))))))]
          [(cell? x)
            (equal-o x
              (call/amb<-
                (lambda (<-)
                  (for-each (lambda (fact) (when (equal? (cdr fact) y) (<- (car fact))))
                            (cell-state facts)))))]
          [(cell? y)
            (equal-o y
              (call/amb<-
                (lambda (<-)
                  (for-each (lambda (fact) (when (equal? (car fact) x) (<- (cdr fact))))
                            (cell-state facts)))))]
          [else (unless (member (cons x y) (cell-state facts)) (amb))]))
  (define (:-! facts x y)
    (when (cell? x) (add-observer! x '= (lambda () (:-! facts (cell-state x) y))))
    (when (cell? y) (add-observer! y '= (lambda () (:-! facts x (cell-state y)))))
    (unless (or (cell? x) (cell? y))
      (unless (member (cons x y) (cell-state facts))
        (send-message! facts (make-generic-update-message (cons (cons x y) (cell-state facts)))))))
  (cut!)
  (let ([has-follower (make-cell 'has-follower generic-inbox '())])
    (:-! has-follower "Han Solo" "Chewbacca")
    (:-! has-follower "Luke Skywalker" "Han Solo")
    (:-! has-follower "Obi Wan" "Luke Skywalker")
    (:-! has-follower "Obi Wan" "Anakin Skywalker")
    (let ([x (make-cell 'x unification-inbox)])
      (:-? has-follower "Obi Wan" x)
      (:-? has-follower x "Han Solo")
      (assert (string=? (cell-state x) "Luke Skywalker")))))
