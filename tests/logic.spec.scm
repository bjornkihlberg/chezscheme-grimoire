#!chezscheme

(import (chezscheme)
        (logic)
        (only (stream) stream stream->list)
        (dbg))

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
            (assert (equal? (condition-message e) "expected (state? state) but got ~s"))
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

(assert (equal? (stream->list (run-logic logic-failure))
                '()))

(assert (equal? (stream->list (run-logic (logic-pure 44)))
                '(44)))

(assert (equal? (stream->list (run-logic (stream->logic (stream 1 2 3))))
                '(1 2 3)))

(assert (equal? (stream->list (run-logic (logic-flat-map logic-pure (stream->logic (stream 1 2 3)))))
                '(1 2 3)))
