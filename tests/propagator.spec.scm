#!chezscheme

(import (chezscheme)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "unknown response message from reducer: ~s"))
            (assert (equal? (condition-irritants e)
                            '(hail)))]
          [else (raise e)])
  (let ([c (cell 'c #f (lambda (message state) 'hail))])
    (cell-message! c 44))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "unknown response message from reducer: ~s"))
            (assert (equal? (condition-irritants e)
                            '((greeting 44))))]
          [else (raise e)])
  (let ([c (cell 'c #f (lambda (message state) `(greeting ,message)))])
    (cell-message! c 44))
  (assert #f))

(assert (equal? (format "~s" (cell 'x 1337)) "#[cell x 1337]"))

(let ([c0 (cell 'c0 #f delayed-initialization-reducer)]
      [c1 (cell 'c1 #f delayed-initialization-reducer)])
  (cell-watch! c0 (lambda (data) (cell-message! c1 (add1 data))))
  (cell-watch! c1 (lambda (data) (cell-message! c0 (sub1 data))))
  (assert (not (observe c0)))
  (assert (not (observe c1)))
  (let ([x (amb 'c0 'c1 #f)])
    (assert (not (observe c0)))
    (assert (not (observe c1)))
    (when x
      (case x
        [c0 (cell-message! c0 8)
            (assert (= (observe c0) 8))
            (assert (= (observe c1) 9))]
        [c1 (cell-message! c1 8)
            (assert (= (observe c0) 7))
            (assert (= (observe c1) 8))])
      (amb))
    (assert (not (observe c0)))
    (assert (not (observe c1)))))

(assert (equal? (observe 5) 5))

(let ([c (cell 'c #f (lambda (message state) `(done ,message)))])
  (cell-message! c 44)
  (assert (equal? (observe c) 44))
  (cell-message! c 45)
  (assert (equal? (observe c) 44)))
