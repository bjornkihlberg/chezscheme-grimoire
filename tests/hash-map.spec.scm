#!chezscheme

(import (chezscheme)
        (hash-map)
        (dbg))

(assert (hash-map? hash-map-empty))
(assert (hash-map-empty? hash-map-empty))
(assert (zero? (hash-map-size hash-map-empty)))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-empty?))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-empty? 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("yo")))]
          [else (raise e)])
  (hash-map-insert "yo" 1 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '(1)))]
          [else (raise e)])
  (hash-map-insert hash-map-empty 1 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-insert hash-map-empty (cons 1 2) 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected unique keys but got ~s"))
            (assert (equal? (condition-irritants e) '(1)))]
          [else (raise e)])
  (hash-map-insert hash-map-empty (cons 4 7) (cons 1 2) (cons 3 7) (cons 1 7))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-lookup))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-lookup "huey" "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map-delete "huey" "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected unique keys but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map-delete hash-map-empty 2 "huey" "dewey" "huey")
  (assert #f))

(define hm0 (hash-map-insert hash-map-empty '[a . 1]))

(assert (not (hash-map-empty? hm0)))
(assert (fx= (hash-map-size hm0) 1))
(assert (equal? (hash-map-lookup 'a hm0) '[a . 1]))
(assert (not (hash-map-lookup 'b hm0)))

(assert (equal? hm0 (hash-map-insert hash-map-empty '[a . 1])))
(assert (not (equal? hm0 (hash-map-insert hash-map-empty '[a . 2]))))
(assert (not (equal? hm0 (hash-map-insert hash-map-empty '[b . 1]))))

(assert (= (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[a . 1]))))
(assert (not (equal? (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[a . 2])))))
(assert (not (equal? (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[b . 1])))))

(parameterize ([internal-hash-procedure
                  (lambda (k)
                    (case k
                      [a #b0010]
                      [b #b0001]
                      [c #b0110]
                      [d #b0101]
                      [else (assert #f)]))])
  (let ([hm1 (hash-map-insert hash-map-empty '[a . 1] '[b . 2] '[c . 3])])
    (assert (fx= (hash-map-size hm1) 3))
    (assert (equal? (hash-map-lookup 'a hm1) '[a . 1]))
    (assert (equal? (hash-map-lookup 'b hm1) '[b . 2]))
    (assert (equal? (hash-map-lookup 'c hm1) '[c . 3]))
    (assert (not (hash-map-lookup 'd hm1)))))

(parameterize ([internal-hash-procedure
                  (lambda (k)
                    (case k
                      [a #b0010]
                      [b #b0001]
                      [c #b0110]
                      [else (assert #f)]))])
  (assert (equal? (format "~s" (hash-map-insert hash-map-empty '[a . 1] '[b . 2] '[c . 3]))
                  "#[hash-map { _ {b : 2} { _ {a : 1} _ {c : 3} } _ }]")))

(parameterize ([internal-hash-procedure
                  (lambda (k)
                    (case k
                      [a #b0100]
                      [b #b0001]
                      [else (assert #f)]))])
  (assert (equal? (format "~s" (hash-map-insert hash-map-empty '[a . 1] '[b . 2]))
                  "#[hash-map { {a : 1} {b : 2} _ _ }]")))
