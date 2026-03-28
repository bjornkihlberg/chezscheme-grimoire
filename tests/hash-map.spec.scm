#!chezscheme

(import (chezscheme)
        (hash-map)
        (tests generator)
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
  (hash-map-insert 1 87 "yo")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-lookup))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-lookup "huey" "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("dewey")))]
          [else (raise e)])
  (hash-map-delete "huey" "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'alist->hash-map))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (alist->hash-map "huey" "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'alist->hash-map))
            (assert (equal? (condition-message e) "expected (list? alist-k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '("dewey")))]
          [else (raise e)])
  (alist->hash-map "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map->alist))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map->alist "louie")
  (assert #f))

(define (gen:value)
  ((gen:one-of
      gen:char
      (gen:string (random 10))
      (gen:fixnum -10000000 10000000)
      (gen:flonum -10000000.0 10000000.0)
      (gen:list-of (random 5) gen:value))))

(parameterize ([random-seed 123456])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 100) 2)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (let*-values ([(alist-k/v-0 alist-k/v-1) (partition (lambda (k) (zero? (random 3))) alist-k/v)]
                      [(alist-k/v-0 alist-k/v-1)
                        (cond [(null? alist-k/v-0) (values (cons (car alist-k/v-1) alist-k/v-0) (cdr alist-k/v-1))]
                              [(null? alist-k/v-1) (values (cdr alist-k/v-0) (cons (car alist-k/v-0) alist-k/v-1))]
                              [else (values alist-k/v-0 alist-k/v-1)])])
          (let ([hm0-0 (alist->hash-map alist-k/v-0)]
                [hm0-1 (alist->hash-map alist-k/v-1)])
            (assert (hash-map? hm0-0))
            (assert (hash-map? hm0-1))
            (assert (= (hash-map-size hm0-0) (length alist-k/v-0)))
            (assert (= (hash-map-size hm0-1) (length alist-k/v-1)))
            (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm0-0) k/v))
                                    (assert (not (hash-map-lookup (car k/v) hm0-1))))
                      alist-k/v-0)
            (for-each (lambda (k/v) (assert (not (hash-map-lookup (car k/v) hm0-0)))
                                    (assert (equal? (hash-map-lookup (car k/v) hm0-1) k/v)))
                      alist-k/v-1)
            (assert (not (equal? hm0-0 hm0-1)))
            (assert (not (equal? hm0-1 hm0-0)))
            (assert (not (= (equal-hash hm0-0) (equal-hash hm0-1))))
            (let ([hm (alist->hash-map alist-k/v-0)])
              (assert (equal? hm0-0 hm))
              (assert (equal? hm hm0-0)))
            (let*-values ([(alist-k/v-0a alist-k/v-0b) (partition (lambda (k) (zero? (random 2))) alist-k/v-0)]
                          [(alist-k/v-0a alist-k/v-0b)
                            (cond [(null? alist-k/v-0a) (values (cons (car alist-k/v-0b) alist-k/v-0a) (cdr alist-k/v-0b))]
                                  [else (values alist-k/v-0a alist-k/v-0b)])]
                          [(alist-k/v-0a) (map (lambda (k/v) (cons (car k/v) (gen:value))) alist-k/v-0a)])
              (let ([hm (alist->hash-map hm0-0 alist-k/v-0a)])
                (assert (hash-map? hm))
                (assert (= (hash-map-size hm) (hash-map-size hm0-0)))
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm) k/v)))
                          alist-k/v-0a)
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm) k/v)))
                          alist-k/v-0b)
                (assert (not (equal? hm0-0 hm)))
                (assert (not (equal? hm hm0-0)))
                (assert (not (= (equal-hash hm0-0) (equal-hash hm))))))
            (let ([hm1-0 (alist->hash-map hm0-0 alist-k/v-1)]
                  [hm1-1 (alist->hash-map hm0-1 alist-k/v-0)])
              (assert (hash-map? hm1-0))
              (assert (hash-map? hm1-1))
              (assert (= (hash-map-size hm1-0) size))
              (assert (= (hash-map-size hm1-1) size))
              (assert (equal? hm1-0 hm1-1))
              (assert (equal? hm1-1 hm1-0))
              (assert (= (equal-hash hm1-0) (equal-hash hm1-1)))
              (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm1-0) k/v))
                                      (assert (equal? (hash-map-lookup (car k/v) hm1-1) k/v)))
                        alist-k/v))))))))

(parameterize ([random-seed 23457])
  (do ([i 5 (fx1- i)])
      ((fxzero? i))
    (let ([size (random 10)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (for-each (lambda (k/v) (assert (member k/v alist-k/v)))
                  (hash-map->alist (alist->hash-map alist-k/v)))))))

(assert (equal? (format "~s" (alist->hash-map '([a . 1] [b . 2] [c . 3])))
                "#[hash-map 3]"))

(assert (equal? (hash-map-delete (gensym) hash-map-empty) hash-map-empty))

(parameterize ([random-seed 234567])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 100) 2)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (let*-values ([(alist-k/v-0 alist-k/v-1) (partition (lambda (k) (zero? (random 3))) alist-k/v)]
                      [(alist-k/v-0 alist-k/v-1)
                        (cond [(null? alist-k/v-0) (values (cons (car alist-k/v-1) alist-k/v-0) (cdr alist-k/v-1))]
                              [(null? alist-k/v-1) (values (cdr alist-k/v-0) (cons (car alist-k/v-0) alist-k/v-1))]
                              [else (values alist-k/v-0 alist-k/v-1)])])
          (let ([hm0 (alist->hash-map alist-k/v-0)])
            (for-each (lambda (k/v)
                        (assert (not (hash-map-lookup (car k/v) hm0)))
                        (let ([hm1 (hash-map-delete (car k/v) hm0)])
                          (assert (hash-map? hm1))
                          (assert (equal? hm1 hm0))
                          (assert (= (hash-map-size hm0) (hash-map-size hm1)))
                          (assert (not (hash-map-lookup (car k/v) hm1)))))
                      alist-k/v-1)))))))

(parameterize ([random-seed 345678])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 30) 1)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (let ([hm0 (alist->hash-map alist-k/v)])
          (for-each (lambda (k/v)
                      (assert (equal? (hash-map-lookup (car k/v) hm0) k/v))
                      (let ([hm1 (hash-map-delete (car k/v) hm0)])
                        (assert (hash-map? hm1))
                        (assert (= (sub1 (hash-map-size hm0)) (hash-map-size hm1)))
                        (assert (equal? hm1 (alist->hash-map (remp (lambda (item) (equal? (car k/v) (car item))) alist-k/v))))
                        (assert (not (hash-map-lookup (car k/v) hm1)))))
                    alist-k/v))))))
