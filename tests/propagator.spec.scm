#!chezscheme

(import (chezscheme)
        (hash-set)
        (propagator)
        (amb)
        (dbg))

(assert (unbound? (cell-state (make-cell 'c))))
(assert (string=? (format #f "~s" (make-cell 'c))
                  "#[cell c #1 #:unbound]"))

(cut!)

(let ([c (make-cell 'c)])
  (define c-hash (equal-hash c))
  (assert (= c-hash (equal-hash c)))
  (send-message! c 42)
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #2 42]"))
  (send-message! c 42)
  (assert (= (cell-state c) 42))
  (assert (string=? (format #f "~s" c)
                    "#[cell c #2 42]"))
  (let ([x (make-cell 'c)])
    (send-message! x 42)
    (assert (not (= (equal-hash c) (equal-hash x))))))

(guard (e [(amb-condition? e) (void)]
          [else (raise e)])
  (let ([c (make-cell 'c)])
    (send-message! c 13)
    (assert (= (cell-state c) 13))
    (send-message! c 12))
  (assert #f))

(let ([c (make-cell 'c)])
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

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (send-message! x 'number)
  (send-message! y 'number)
  (add-observer! x (lambda () (when (number? (cell-state x)) (send-message! y (add1 (cell-state x))))))
  (add-observer! y (lambda () (when (number? (cell-state y)) (send-message! x (sub1 (cell-state y))))))
  (send-message! x 55)
  (assert (= (cell-state x) 55))
  (assert (= (cell-state y) 56)))

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (add-observer! x (lambda () (send-message! y (cell-state x))))
  (add-observer! y (lambda () (send-message! x (cell-state y))))
  (send-message! x 'string)
  (assert (symbol=? (cell-state x) 'string))
  (assert (symbol=? (cell-state y) 'string)))

(let ([x (make-cell 'x my-inbox)]
      [y (make-cell 'y my-inbox)])
  (send-message! x 98)
  (add-observer! x (lambda () (when (number? (cell-state x)) (send-message! y (add1 (cell-state x))))))
  (add-observer! y (lambda () (when (number? (cell-state y)) (send-message! x (sub1 (cell-state y))))))
  (assert (= (cell-state x) 98))
  (assert (= (cell-state y) 99)))

(let ([x (make-cell 'x)]
      [y (make-cell 'y)]
      [z (make-cell 'y)])
  (add-observer! x
    (lambda ()
      (cond [(fixnum? (cell-state y)) (send-message! z (fx+ (cell-state x) (cell-state y)))]
            [(fixnum? (cell-state z)) (send-message! y (fx- (cell-state z) (cell-state x)))])))
  (add-observer! y
    (lambda ()
      (cond [(fixnum? (cell-state x)) (send-message! z (fx+ (cell-state x) (cell-state y)))]
            [(fixnum? (cell-state z)) (send-message! x (fx- (cell-state z) (cell-state y)))])))
  (add-observer! z
    (lambda ()
      (cond [(fixnum? (cell-state x)) (send-message! y (fx- (cell-state z) (cell-state x)))]
            [(fixnum? (cell-state y)) (send-message! x (fx- (cell-state z) (cell-state y)))])))
  (assert (unbound? (cell-state x)))
  (assert (unbound? (cell-state y)))
  (assert (unbound? (cell-state z)))
  (send-message! z 7)
  (assert (unbound? (cell-state x)))
  (assert (unbound? (cell-state y)))
  (assert (= (cell-state z) 7))
  (send-message! x (amb 3 9))
  (when (= (cell-state x) 3)
    (assert (= (cell-state x) 3))
    (assert (= (cell-state y) 4))
    (assert (= (cell-state z) 7))
    (amb))
  (assert (= (cell-state x) 9))
  (assert (= (cell-state y) -2))
  (assert (= (cell-state z) 7)))
