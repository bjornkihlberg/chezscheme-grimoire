#!chezscheme

(import (chezscheme)
        (hash-map)
        (tests generator)
        (dbg))

(assert (hash-map? (hash-map)))
(assert (zero? (hash-map-size (hash-map))))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("sup")))]
          [else (raise e)])
  (hash-map-insert "sup")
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
  (hash-map-insert (hash-map) 1 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-insert))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-map-insert (hash-map) '[1 . 2] 87)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-lookup))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map-lookup "huey" "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map-delete "huey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-delete))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map-delete "huey" "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '("huey")))]
          [else (raise e)])
  (hash-map "huey" "dewey")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map))
            (assert (equal? (condition-message e) "expected (pair? k/v) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map '["huey" . "dewey"] "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map->alist))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map->alist "louie")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-each))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-for-each "louie" 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-each))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-map-for-each (hash-map) 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-each))
            (assert (equal? (condition-message e) "expected (= (procedure-arity-mask f) #b100) but got ~a"))
            (assert (equal? (condition-irritants e) '("#b1000")))]
          [else (raise e)])
  (hash-map-for-each (hash-map) (lambda (a b c) (assert #f)))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-all))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-for-all "louie" 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-all))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-map-for-all (hash-map) 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-for-all))
            (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask f))"))]
          [else (raise e)])
  (hash-map-for-all (hash-map) (lambda (a b c) (assert #f)))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-exists))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-exists "louie" 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-exists))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-map-exists (hash-map) 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-exists))
            (assert (equal? (condition-message e) "expected (logbit? 2 (procedure-arity-mask f))"))]
          [else (raise e)])
  (hash-map-exists (hash-map) (lambda (a b c) (assert #f)))
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-fold))
            (assert (equal? (condition-message e) "expected (hash-map? hm) but got ~s"))
            (assert (equal? (condition-irritants e) '("louie")))]
          [else (raise e)])
  (hash-map-fold "louie" 5 4)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-fold))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-map-fold (hash-map) 7 5)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-map-fold))
            (assert (equal? (condition-message e) "expected (logbit? 3 (procedure-arity-mask f))"))]
          [else (raise e)])
  (hash-map-fold (hash-map) "yo" (lambda (a b) (assert #f)))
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
          (let ([hm0-0 (apply hash-map alist-k/v-0)]
                [hm0-1 (apply hash-map alist-k/v-1)])
            (assert (hash-map? hm0-0))
            (assert (hash-map? hm0-1))
            (assert (= (hash-map-size hm0-0) (length alist-k/v-0)))
            (assert (= (hash-map-size hm0-1) (length alist-k/v-1)))
            (for-each (lambda (k/v) (assert (equal? (hash-map-lookup hm0-0 (car k/v)) k/v))
                                    (assert (not (hash-map-lookup hm0-1 (car k/v)))))
                      alist-k/v-0)
            (for-each (lambda (k/v) (assert (not (hash-map-lookup hm0-0 (car k/v))))
                                    (assert (equal? (hash-map-lookup hm0-1 (car k/v)) k/v)))
                      alist-k/v-1)
            (hash-map-for-each hm0-0
              (lambda (k v) (assert (member (cons k v) alist-k/v-0))
                            (assert (not (member (cons k v) alist-k/v-1)))))
            (hash-map-for-each hm0-1
              (lambda (k v) (assert (not (member (cons k v) alist-k/v-0)))
                            (assert (member (cons k v) alist-k/v-1))))
            (assert (not (equal? hm0-0 hm0-1)))
            (assert (not (equal? hm0-1 hm0-0)))
            (assert (equal? (hash-map-insert hm0-0) hm0-0))
            (assert (equal? (hash-map-insert hm0-1) hm0-1))
            (assert (not (= (equal-hash hm0-0) (equal-hash hm0-1))))
            (let ([hm (apply hash-map alist-k/v-0)])
              (assert (equal? hm0-0 hm))
              (assert (equal? hm hm0-0)))
            (let*-values ([(alist-k/v-0a alist-k/v-0b) (partition (lambda (k) (zero? (random 2))) alist-k/v-0)]
                          [(alist-k/v-0a alist-k/v-0b)
                            (cond [(null? alist-k/v-0a) (values (cons (car alist-k/v-0b) alist-k/v-0a) (cdr alist-k/v-0b))]
                                  [else (values alist-k/v-0a alist-k/v-0b)])]
                          [(alist-k/v-0a) (map (lambda (k/v) (cons (car k/v) (gen:value))) alist-k/v-0a)])
              (let ([hm (apply hash-map-insert hm0-0 alist-k/v-0a)])
                (assert (hash-map? hm))
                (assert (= (hash-map-size hm) (hash-map-size hm0-0)))
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup hm (car k/v)) k/v)))
                          alist-k/v-0a)
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup hm (car k/v)) k/v)))
                          alist-k/v-0b)
                (assert (not (equal? hm0-0 hm)))
                (assert (not (equal? hm hm0-0)))
                (assert (not (= (equal-hash hm0-0) (equal-hash hm))))))
            (let ([hm1-0 (apply hash-map-insert hm0-0 alist-k/v-1)]
                  [hm1-1 (apply hash-map-insert hm0-1 alist-k/v-0)])
              (assert (hash-map? hm1-0))
              (assert (hash-map? hm1-1))
              (assert (= (hash-map-size hm1-0) size))
              (assert (= (hash-map-size hm1-1) size))
              (assert (equal? hm1-0 hm1-1))
              (assert (equal? hm1-1 hm1-0))
              (assert (= (equal-hash hm1-0) (equal-hash hm1-1)))
              (for-each (lambda (k/v) (assert (equal? (hash-map-lookup hm1-0 (car k/v)) k/v))
                                      (assert (equal? (hash-map-lookup hm1-1 (car k/v)) k/v)))
                        alist-k/v))))))))

(parameterize ([random-seed 23457])
  (do ([i 5 (fx1- i)])
      ((fxzero? i))
    (let ([size (random 10)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (for-each (lambda (k/v) (assert (member k/v alist-k/v)))
                  (hash-map->alist (apply hash-map alist-k/v)))))))

(assert (equal? (format "~s" (apply hash-map '([a . 1] [b . 2] [c . 3])))
                "#[hash-map (a 1) (c 3) (b 2)]"))

(let ([hm0 (hash-map '[71 . 1] '[#\G . 2])]
      [hm1 (hash-map '[#\G . 2] '[71 . 1])]
      [hm2 (hash-map '[71 . 1] '[#\G . 1])]
      [hm3 (hash-map '[#\G . 1] '[71 . 1])])
  (assert (equal? (format "~s" hm0) "#[hash-map (71 1) (#\\G 2)]"))
  (assert (equal? (format "~s" hm1) "#[hash-map (71 1) (#\\G 2)]"))
  (assert (equal? (format "~s" hm2) "#[hash-map (#\\G 1) (71 1)]"))
  (assert (equal? (format "~s" hm3) "#[hash-map (71 1) (#\\G 1)]"))
  (assert (equal? hm0 hm1))
  (assert (= (equal-hash hm0) (equal-hash hm1)))
  (assert (equal? hm2 hm3))
  (assert (= (equal-hash hm2) (equal-hash hm3))))

(let ([hm (hash-map)])
  (assert (eq? (hash-map-delete hm) hm))
  (assert (eq? (hash-map-delete hm (gensym)) hm)))

(let ([a (gensym)] [b (gensym)] [c (gensym)] [x (gensym)])
  (assert (equal? (hash-map-delete (hash-map `[,a . 1] `[,b . 2] `[,c . 3]) a x c) (hash-map `[,b . 2]))))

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
          (let ([hm0 (apply hash-map alist-k/v-0)])
            (for-each (lambda (k/v)
                        (assert (not (hash-map-lookup hm0 (car k/v))))
                        (let ([hm1 (hash-map-delete hm0 (car k/v))])
                          (assert (hash-map? hm1))
                          (assert (equal? hm1 hm0))
                          (assert (= (hash-map-size hm0) (hash-map-size hm1)))
                          (assert (not (hash-map-lookup hm1 (car k/v))))))
                      alist-k/v-1)))))))

(parameterize ([random-seed 345678])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 30) 1)])
      (let ([alist-k/v (map cons ((gen:list-of-unique size gen:value)) ((gen:list-of size gen:value)))])
        (let ([hm0 (apply hash-map alist-k/v)])
          (for-each (lambda (k/v)
                      (assert (equal? (hash-map-lookup hm0 (car k/v)) k/v))
                      (let ([hm1 (hash-map-delete hm0 (car k/v))])
                        (assert (hash-map? hm1))
                        (assert (= (sub1 (hash-map-size hm0)) (hash-map-size hm1)))
                        (assert (equal? hm1 (apply hash-map (remp (lambda (item) (equal? (car k/v) (car item))) alist-k/v))))
                        (assert (not (hash-map-lookup hm1 (car k/v))))))
                    alist-k/v))))))

(let ([i 0])
  (hash-map-for-each (hash-map '[600000 . 20] '[4000 . 1] '[50000 . 300])
    (lambda (k v) (set! i (+ i k v))))
  (assert (= i 654321)))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([v0 (force gen:value)]
          [v1 (force gen:value)]
          [v2 (force gen:value)]
          [k0 (+ 2 (random 1000))])
      (let ([k1 (* -1 (add1 k0))]
            [k2 (integer->char k0)])
        (let ([hm (hash-map (cons k0 v0))])
          (assert (= (hash-map-size hm) 1))
          (assert (equal? (hash-map-lookup hm k0) (cons k0 v0)))
          (assert (not (hash-map-lookup hm k1)))
          (assert (not (hash-map-lookup hm k2))))
        (let ([hm (hash-map (cons k0 v0) (cons k2 v2))])
          (assert (= (hash-map-size hm) 2))
          (assert (equal? (hash-map-lookup hm k0) (cons k0 v0)))
          (assert (not (hash-map-lookup hm k1)))
          (assert (equal? (hash-map-lookup hm k2) (cons k2 v2)))
          (assert (equal? hm (hash-map (cons k2 v2) (cons k0 v0)))))
        (let ([hm (hash-map (cons k0 v0) (cons k2 v2) (cons k0 v1))])
          (assert (= (hash-map-size hm) 2))
          (assert (equal? (hash-map-lookup hm k0) (cons k0 v1)))
          (assert (not (hash-map-lookup hm k1)))
          (assert (equal? (hash-map-lookup hm k2) (cons k2 v2)))
          (assert (equal? hm (hash-map (cons k0 v1) (cons k2 v2))))
          (assert (equal? hm (hash-map (cons k2 v2) (cons k0 v1))))
          (let ([hm (hash-map-delete hm k1)])
          (assert (= (hash-map-size hm) 2))
            (assert (equal? (hash-map-lookup hm k0) (cons k0 v1)))
            (assert (not (hash-map-lookup hm k1)))
            (assert (equal? (hash-map-lookup hm k2) (cons k2 v2))))
          (let ([hm (hash-map-delete hm k0)])
            (assert (= (hash-map-size hm) 1))
            (assert (not (hash-map-lookup hm k0)))
            (assert (not (hash-map-lookup hm k1)))
            (assert (equal? (hash-map-lookup hm k2) (cons k2 v2))))
          (let ([hm (hash-map-delete hm k2)])
            (assert (= (hash-map-size hm) 1))
            (assert (equal? (hash-map-lookup hm k0) (cons k0 v1)))
            (assert (not (hash-map-lookup hm k1)))
            (assert (not (hash-map-lookup hm k2)))))
        (let ([hm0 (hash-map (cons k0 v0) (cons k1 v1) (cons k2 v2))]
              [hm1 (hash-map (cons k1 v1) (cons k0 v0) (cons k2 v2))]
              [hm2 (hash-map (cons k1 v1) (cons k2 v2) (cons k0 v0))]
              [hm3 (hash-map (cons k2 v2) (cons k1 v1) (cons k0 v0))]
              [hm4 (hash-map (cons k2 v2) (cons k0 v0) (cons k1 v1))])
          (assert (= 3  (hash-map-size hm0)
                        (hash-map-size hm1)
                        (hash-map-size hm2)
                        (hash-map-size hm3)
                        (hash-map-size hm4)))
          (assert (=  (equal-hash hm0)
                      (equal-hash hm1)
                      (equal-hash hm2)
                      (equal-hash hm3)
                      (equal-hash hm4))))))))

(assert (equal? (hash-map-for-all (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (symbol? k)))
                #t))

(assert (equal? (hash-map-for-all (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (not (eq? k 'b))))
                #f))

(assert (equal? (hash-map-for-all (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (number? v)))
                #t))

(assert (equal? (hash-map-for-all (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (odd? v)))
                #f))

(assert (equal? (hash-map-exists (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (and (eq? k 'b) v)))
                2))

(assert (equal? (hash-map-exists (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (string? k)))
                #f))

(assert (equal? (hash-map-exists (hash-map (cons 'a 1) (cons 'b "hello") (cons 'c 3))
                  (lambda (k v) (and (string? v) "greetings")))
                "greetings"))

(assert (equal? (hash-map-exists (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3))
                  (lambda (k v) (and (even? v) k)))
                'b))

(assert (equal? (hash-map-fold (hash-map (cons 'a 1) (cons 'b 2) (cons 'c 3)) -100
                  (lambda (acc #:k v) (+ acc v)))
                -94))

(assert (equal? (hash-map-fold (hash-map (cons 'a 1) (cons 'b 2) (cons "c" 3)) -100
                  (lambda (acc k v) (if (symbol? k) (+ acc v) acc)))
                -97))
