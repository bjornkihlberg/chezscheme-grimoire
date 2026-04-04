#!chezscheme

(import (chezscheme)
        (propagator)
        (amb)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "unknown response message: ~s"))
            (assert (equal? (condition-irritants e)
                            '(hail)))]
          [else (raise e)])
  (let ([c (cell 'c #f '() (lambda (#:state #:watchers) (assert #f)) (lambda (#:message #:state) 'hail))])
    (cell-message! c 44))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "unknown response message: ~s"))
            (assert (equal? (condition-irritants e)
                            '((greeting 44))))]
          [else (raise e)])
  (let ([c (cell 'c #f '() (lambda (#:state #:watchers) (assert #f)) (lambda (message #:state) `(greeting ,message)))])
    (cell-message! c 44))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unification-on-watch))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "expected (list? watchers) but got ~s"))
            (assert (equal? (condition-irritants e)
                            '(0)))]
          [else (raise e)])
  (let ([c (cell 'c #f 0 unification-on-watch delayed-initialization-on-message)])
    (cell-message! c 44))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'unification-on-watch))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "expected (cell? watcher) but got ~s"))
            (assert (equal? (condition-irritants e)
                            '(70)))]
          [else (raise e)])
  (let ([c (cell 'c #f '() unification-on-watch delayed-initialization-on-message)])
    (cell-watch! c (cons 70 (cell-watchers c)))
    (cell-message! c 44))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "cell is done, can't receive done message: ~s"))
            (assert (equal? (condition-irritants e)
                            '((done 45))))]
          [else (raise e)])
  (let ([c (cell 'c #f 0 (lambda (#:state #:watchers) (void)) (lambda (message state) `(done ,message)))])
    (cell-message! c 44)
    (assert (equal? (observe c) 44))
    (cell-message! c 45))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-message!))
            (assert (message-condition? e))
            (assert (irritants-condition? e))
            (assert (string=? (condition-message e)
                              "cell is done, can't receive update message: ~s"))
            (assert (equal? (condition-irritants e)
                            '((update 44))))]
          [else (raise e)])
  (let ([c (cell 'c #f #f (lambda (#:state #:watchers) (assert #f)) (lambda (message state) `(update ,message)))])
    (cell-message! c 44))
  (assert #f))

(let ([c (cell 'c #f #f (lambda (#:state #:watchers) (assert #f)) (lambda (#:message #:state) (assert #f)))])
  (guard (e [(and (who-condition? e) (eq? (condition-who e) 'cell-watch!))
              (assert (message-condition? e))
              (assert (irritants-condition? e))
              (assert (string=? (condition-message e)
                                "cell ~s is done, can't receive new watchers"))
              (assert (equal? (condition-irritants e)
                              (list c)))]
            [else (raise e)])
    (cell-watch! c 30)
    (assert #f)))

(assert (equal? (format "~s" (cell 'x 1337 #f (lambda (#:state #:watchers) (assert #f)) delayed-initialization-on-message)) "#[cell x 1337]"))

(let ([c0 (cell 'c0 #f '() unification-on-watch delayed-initialization-on-message)]
      [c1 (cell 'c1 #f '() unification-on-watch delayed-initialization-on-message)])
  (cell-watch! c0 (cons c1 (cell-watchers c0)))
  (cell-watch! c1 (cons c0 (cell-watchers c1)))
  (assert (not (observe c0)))
  (assert (not (observe c1)))
  (let ([x (amb 'c0 'c1 #f)])
    (assert (not (observe c0)))
    (assert (not (observe c1)))
    (when x
      (case x
        [c0 (cell-message! c0 8)
            (assert (= (observe c0) 8))
            (assert (= (observe c1) 8))]
        [c1 (cell-message! c1 6)
            (assert (= (observe c0) 6))
            (assert (= (observe c1) 6))])
      (amb))
    (assert (not (observe c0)))
    (assert (not (observe c1)))))

(let ([c0 (cell 'c0 #f '() unification-on-watch mutable-cell-on-message)]
      [c1 (cell 'c1 #f '() unification-on-watch mutable-cell-on-message)])
  (cell-watch! c0 (cons c1 (cell-watchers c0)))
  (cell-watch! c1 (cons c0 (cell-watchers c1)))
  (assert (not (observe c0)))
  (assert (not (observe c1)))
  (let ([x (amb 'c0 'c1 #f)])
    (assert (not (observe c0)))
    (assert (not (observe c1)))
    (when x
      (case x
        [c0 (cell-message! c0 8)
            (assert (= (observe c0) 8))
            (assert (= (observe c1) 8))
            (cell-message! c0 9)
            (assert (= (observe c0) 9))
            (assert (= (observe c1) 9))]
        [c1 (cell-message! c1 6)
            (assert (= (observe c0) 6))
            (assert (= (observe c1) 6))])
      (amb))
    (assert (not (observe c0)))
    (assert (not (observe c1)))))

(assert (equal? (observe 5) 5))
