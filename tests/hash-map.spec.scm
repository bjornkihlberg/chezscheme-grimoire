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

(let ([hm0 (hash-map-insert hash-map-empty '[a . 1])])
  (assert (not (hash-map-empty? hm0)))
  (assert (fx= (hash-map-size hm0) 1))
  (assert (equal? (hash-map-lookup 'a hm0) '[a . 1]))
  (assert (not (hash-map-lookup 'b hm0)))

  (assert (equal? hm0 (hash-map-insert hash-map-empty '[a . 1])))
  (assert (not (equal? hm0 (hash-map-insert hash-map-empty '[a . 2]))))
  (assert (not (equal? hm0 (hash-map-insert hash-map-empty '[b . 1]))))

  (assert (= (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[a . 1]))))
  (assert (not (equal? (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[a . 2])))))
  (assert (not (equal? (equal-hash hm0) (equal-hash (hash-map-insert hash-map-empty '[b . 1]))))))

(define (gen:char) (integer->char (random #xFF)))

(define (gen:string n)
  (let ([s (make-string n)])
    (do ([i 0 (fx1+ i)])
        ((fx>= i n) s)
      (string-set! s i (gen:char)))))

(define (gen:fx lower upper)
  (+ (random (- upper lower)) lower))

(define (gen:fl lower upper)
  (+ (* (random 1.0) (- upper lower)) lower))

(define (gen:value)
  (let ([gens (vector gen:char
                      (lambda () (gen:string (random 10)))
                      (lambda () (gen:fx -10000000 10000000))
                      (lambda () (gen:fl -10000000.0 10000000.0))
                      (lambda () (gen:list (random 5) gen:value)))])
    ((vector-ref gens (random (vector-length gens))))))

(define (gen:list n gen)
  (let loop ([acc '()] [n n])
    (if (positive? n)
        (loop (cons (gen) acc) (sub1 n))
        acc)))

(define (gen:set n gen)
  (let loop ([acc '()] [n n])
    (if (positive? n)
        (let ([item (gen)])
          (if (member item acc)
              (loop acc n)
              (loop (cons item acc) (sub1 n))))
        acc)))

(parameterize ([random-seed 123456])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 100) 2)])
      (let ([alist-k/v (map cons (gen:set size gen:value) (gen:list size gen:value))])
        (let*-values ([(alist-k/v-0 alist-k/v-1) (partition (lambda (k) (zero? (random 3))) alist-k/v)]
                      [(alist-k/v-0 alist-k/v-1)
                        (cond [(null? alist-k/v-0) (values (cons (car alist-k/v-1) alist-k/v-0) (cdr alist-k/v-1))]
                              [(null? alist-k/v-1) (values (cdr alist-k/v-0) (cons (car alist-k/v-0) alist-k/v-1))]
                              [else (values alist-k/v-0 alist-k/v-1)])])
          (let ([hm0-0 (apply hash-map-insert hash-map-empty alist-k/v-0)]
                [hm0-1 (apply hash-map-insert hash-map-empty alist-k/v-1)])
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
            (let ([hm (apply hash-map-insert hash-map-empty alist-k/v-0)])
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
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm) k/v)))
                          alist-k/v-0a)
                (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm) k/v)))
                          alist-k/v-0b)))
            (let ([hm1-0 (apply hash-map-insert hm0-0 alist-k/v-1)]
                  [hm1-1 (apply hash-map-insert hm0-1 alist-k/v-0)])
              (assert (hash-map? hm1-0))
              (assert (hash-map? hm1-1))
              (assert (= (hash-map-size hm1-0) size))
              (assert (= (hash-map-size hm1-1) size))
              (assert (equal? hm1-0 hm1-1))
              (assert (equal? hm1-1 hm1-0))
              (for-each (lambda (k/v) (assert (equal? (hash-map-lookup (car k/v) hm1-0) k/v))
                                      (assert (equal? (hash-map-lookup (car k/v) hm1-1) k/v)))
                        alist-k/v))))))))

(assert (equal? (format "~s" (hash-map-insert hash-map-empty '[a . 1] '[b . 2] '[c . 3]))
                "#[hash-map { _ _ { _ { { { {a : 1} _ {c : 3} _ } _ {b : 2} _ } _ _ _ } _ _ } _ }]"))
