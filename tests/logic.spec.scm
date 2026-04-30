#!chezscheme

(import (chezscheme)
        (logic)
        (stream)
        (tests generator)
        (dbg))

(define logic-env (environment '(logic)))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-flat-map))
            (assert (equal? (condition-message e) "expected (procedure? kleisli) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (logic-flat-map 5 eq?)
  (assert #f))

(let ([kleisli (lambda () 55)])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-flat-map))
              (assert (equal? (condition-message e) "expected (logbit? 1 (procedure-arity-mask kleisli)) but got ~s"))
              (assert (equal? (condition-irritants e) (list kleisli)))]
            [else (raise e)])
    (logic-flat-map kleisli eq?)
    (assert #f)))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-flat-map))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(77)))]
          [else (raise e)])
  (logic-flat-map logic-pure 77)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'run-logic))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (run-logic "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'run-logic))
            (assert (equal? (condition-message e) "expected (logic-state? state) but got ~s"))
            (assert (equal? (condition-irritants e) '("goodbye")))]
          [else (raise e)])
  (run-logic (logic-pure 40) "goodbye")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'stream->logic))
            (assert (equal? (condition-message e) "expected (stream? stream) but got ~s"))
            (assert (equal? (condition-irritants e) '(#t)))]
          [else (raise e)])
  (stream->logic #t)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-alternative))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(#t)))]
          [else (raise e)])
  (logic-alternative #t)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-alternative))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(44)))]
          [else (raise e)])
  (logic-alternative (logic-pure 44) 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-interleave))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(#t)))]
          [else (raise e)])
  (logic-interleave #t)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-interleave))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(44)))]
          [else (raise e)])
  (logic-interleave (logic-pure 44) 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'fresh))
            (assert (syntax-violation? e))
            (assert (equal? (condition-message e) "expected identifiers but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            '(fresh ("x" y z y) 1 2 3)))
            (assert (equal? (syntax->datum (syntax-violation-subform e))
                            "x"))]
          [else (raise e)])
  (expand (syntax->annotation #'(fresh ("x" y z y) 1 2 3)) logic-env)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'fresh))
            (assert (syntax-violation? e))
            (assert (equal? (condition-message e) "expected unique identifiers but found duplicate"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            '(fresh (x y z y) 1 2 3)))
            (assert (equal? (syntax->datum (syntax-violation-subform e))
                            'y))]
          [else (raise e)])
  (expand (syntax->annotation #'(fresh (x y z y) 1 2 3)) logic-env)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'logic-not))
            (assert (equal? (condition-message e) "expected (logic? logic) but got ~s"))
            (assert (equal? (condition-irritants e) '(44)))]
          [else (raise e)])
  (logic-not 44)
  (assert #f))

(assert (equal? (stream->list (run-logic logic-failure))
                '()))

(assert (equal? (stream->list (run-logic (logic-pure 44)))
                '(44)))

(assert (equal? (stream->list (run-logic (stream->logic (stream 1 2 3))))
                '(1 2 3)))

(assert (equal? (stream->list (run-logic (logic-flat-map logic-pure (stream->logic (stream 1 2 3)))))
                '(1 2 3)))

(assert (equal? (stream->list (run-logic (logic-alternative)))
                '()))

(assert (equal? (stream->list (run-logic (logic-alternative (logic-pure 13))))
                '(13)))

(assert (equal? (stream->list (run-logic
                                (logic-alternative
                                  (stream->logic (stream 1 2 3))
                                  (stream->logic (stream 'huey 'dewey))
                                  (stream->logic (stream "foo" "bar" "baz")))))
                '(1 2 3 huey dewey "foo" "bar" "baz")))

(assert (equal? (stream->list (run-logic (logic-interleave)))
                '()))

(assert (equal? (stream->list (run-logic (logic-interleave (logic-pure 13))))
                '(13)))

(assert (equal? (stream->list (run-logic
                                (logic-interleave
                                  (stream->logic (stream 1 2 3))
                                  (stream->logic (stream 'huey 'dewey))
                                  (stream->logic (stream "foo" "bar" "baz")))))
                '(1 huey "foo" 2 dewey "bar" 3 "baz")))

(fresh (x)
  (assert (equal? (stream->list (run-logic (logic-flat-map (lambda (#:_) (observe x)) (logic-flat-map (lambda (y) (== x y)) (stream->logic (stream 1 2 3))))))
                  '(1 2 3))))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (== x x)
                      (== 7 x)
                      (observe x))))
                '(7)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (observe (format #f "~s" x)))))
                '("#[logic-variable x]")))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (== x y)
                      (<- `(,_ ,a) (stream->logic (stream '(huey 1) '(dewey 2) '(louie 3))))
                      (== a y)
                      (observe x))))
                '(1 2 3)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (== x y)
                      (<- `(dewey ,a) (stream->logic (stream '(huey 1) '(dewey 2) '(louie 3))))
                      (== y a)
                      (observe x))))
                '(2)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (let loop [i 3] [acc (stream)])
                      (if (fx> i 0)
                          (loop (fx1- i) (stream-cons* i acc))
                          (stream->logic acc)))))
                '(1 2 3)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (conde
                        [(== x y) (== 5 y)]
                        [(== y 3) (== x 7)]
                        [(== x 1) (== 4 x)])
                      (observe x))))
                '(5 7)))

(assert (equal? (stream->list (run-logic (logic-not (logic-pure 5))))
                '()))

(assert (equal? (stream->list (run-logic (logic-not logic-failure)))
                (list (void))))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (== `(,x . 7) `(5 . ,y))
                      (observe (cons x y)))))
                '([5 . 7])))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (== `#(,x 7 1 1 ,y) `#(5 ,y 1 1 7))
                      (observe (vector x y)))))
                '(#(5 7))))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (== `#(,x 7 2 ,y) `#(5 ,y 2 6))
                      (observe (vector x y)))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (=/= 5 4)
                      (== x 2)
                      (observe x))))
                '(2)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (=/= 5 5)
                      (== x 2)
                      (observe x))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (== x 7)
                      (=/= 5 x)
                      (observe x))))
                '(7)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (== x 7)
                      (=/= 7 x)
                      (observe x))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (=/= `(,x ,y) '(3 5))
                      (== x 3)
                      (observe x))))
                '(3)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x)
                      (=/= 7 x)
                      (== x 7)
                      (observe x))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (=/= `(,x ,y) '(3 5))
                      (== x 3)
                      (== y 6)
                      (observe x))))
                '(3)))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (=/= `(,x ,y) '(3 5))
                      (== x 3)
                      (== y 5)
                      (observe x))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (=/= x 3)
                      (=/= `(,x ,y) '(3 5))
                      (== x 3)
                      (== y 6)
                      (observe x))))
                '()))

(assert (equal? (stream->list
                  (run-logic
                    (logic
                      (fresh x y)
                      (=/= `(,x ,y) '(3 5))
                      (=/= x 3)
                      (== x 3)
                      (== y 6)
                      (observe x))))
                '()))

(parameterize ([random-seed 123456])
  (do ([i 10 (fx1- i)])
      ((fxzero? i))
    (assert (equal? (stream->list
                      (run-logic
                        (logic
                          (fresh x y)
                          (let [gen:logic-instructions
                                  (gen:shuffle
                                    (=/= `(,x ,y) '(3 5))
                                    (=/= x 3)
                                    (== x 3)
                                    (== y 6))])
                          (fold-left
                            (lambda (acc logic) (logic-flat-map (lambda (#:_) logic) acc))
                            (logic-pure (void))
                            (force gen:logic-instructions))
                          (observe x))))
                    '()))))

(parameterize ([random-seed 123456])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([t/x
            (force
              (gen:one-of
                (lambda () (cons exact-positive-type (force (gen:fixnum 1 100))))
                (lambda () (cons exact-zero-type 0))
                (lambda () (cons exact-negative-type (force (gen:fixnum -100 0))))))])
      (assert (equal? (dbg (stream->list
                        (run-logic
                          (logic
                            (fresh x t)
                            (let [gen:logic-instructions
                                    (gen:shuffle
                                      (logic
                                        (<- x:t (logic-type-of x))
                                        (== x:t t))
                                      (== x (cdr t/x))
                                      (== (cdr t/x) x)
                                      (== x x))])
                            (fold-left
                              (lambda (acc logic) (logic-flat-map (lambda (#:_) logic) acc))
                              (logic-pure (void))
                              (force gen:logic-instructions))
                            (observe (cons x t))))))
                    `([,(cdr t/x) . ,(car t/x)]))))))
