#!chezscheme

(import (chezscheme)
        (hash-set)
        (tests generator)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set->vector))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (hash-set->vector "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set->list))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '("hello")))]
          [else (raise e)])
  (hash-set->list "hello")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-insert))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-set-insert 87 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-delete))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(87)))]
          [else (raise e)])
  (hash-set-delete 87 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-contains?))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(#f)))]
          [else (raise e)])
  (hash-set-contains? #f 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-union))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(#f)))]
          [else (raise e)])
  (hash-set-union #f 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-union))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(44)))]
          [else (raise e)])
  (hash-set-union (hash-set) 44)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-fold))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-set-fold 5 7 eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-fold))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '("procedure")))]
          [else (raise e)])
  (hash-set-fold (hash-set) #f "procedure")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-fold))
            (assert (equal? (condition-message e) "expected procedure arity 2 but got ~s"))
            (assert (equal? (condition-irritants e) (list number?)))]
          [else (raise e)])
  (hash-set-fold (hash-set) (hash-set) number?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-exists))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-set-exists 5 eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-exists))
            (assert (equal? (condition-message e) "expected (procedure? pred) but got ~s"))
            (assert (equal? (condition-irritants e) '("procedure")))]
          [else (raise e)])
  (hash-set-exists (hash-set) "procedure")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-exists))
            (assert (equal? (condition-message e) "expected procedure arity 1 but got ~s"))
            (assert (equal? (condition-irritants e) (list eq?)))]
          [else (raise e)])
  (hash-set-exists (hash-set) eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-all))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(5)))]
          [else (raise e)])
  (hash-set-for-all 5 eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-all))
            (assert (equal? (condition-message e) "expected (procedure? pred) but got ~s"))
            (assert (equal? (condition-irritants e) '("procedure")))]
          [else (raise e)])
  (hash-set-for-all (hash-set) "procedure")
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-all))
            (assert (equal? (condition-message e) "expected procedure arity 1 but got ~s"))
            (assert (equal? (condition-irritants e) (list eq?)))]
          [else (raise e)])
  (hash-set-for-all (hash-set) eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-each))
            (assert (equal? (condition-message e) "expected (hash-set? hs) but got ~s"))
            (assert (equal? (condition-irritants e) '(10)))]
          [else (raise e)])
  (hash-set-for-each 10 eq?)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-each))
            (assert (equal? (condition-message e) "expected (procedure? f) but got ~s"))
            (assert (equal? (condition-irritants e) '(11)))]
          [else (raise e)])
  (hash-set-for-each (hash-set) 11)
  (assert #f))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'hash-set-for-each))
            (assert (equal? (condition-message e) "expected procedure arity 1 but got ~s"))
            (assert (equal? (condition-irritants e) (list eq?)))]
          [else (raise e)])
  (hash-set-for-each (hash-set) eq?)
  (assert #f))

(assert (hash-set? (hash-set)))
(assert (zero? (hash-set-size (hash-set))))
(assert (string=? (format #f "~s" (hash-set)) "#[hash-set]"))
(assert (string=? (format #f "~s" (hash-set 3)) "#[hash-set 3]"))
(assert (string=? (format #f "~s" (hash-set 'a 'b 'c 1 2 3)) "#[hash-set a 2 c 3 1 b]"))

(let ([hs0 (hash-set 71)]
      [hs1 (hash-set #\G)]
      [hs2 (hash-set 71 #\G)]
      [hs3 (hash-set #\G 71)])
  (assert (= (equal-hash hs0) (equal-hash hs1) (equal-hash hs2) (equal-hash hs3)))
  (assert (not (equal? hs0 hs1)))
  (assert (not (equal? hs0 hs2)))
  (assert (not (equal? hs0 hs3)))
  (assert (not (equal? hs1 hs2)))
  (assert (not (equal? hs1 hs3)))
  (assert (equal? hs2 hs3)))

(let ([hs0 (hash-set 'a 'b 'c 71 #\G)]
      [hs1 (hash-set 'a 'b 'c #\G 71)])
  (assert (string=? (format #f "~s" hs0) "#[hash-set a c #\\G 71 b]"))
  (assert (string=? (format #f "~s" hs1) "#[hash-set a c 71 #\\G b]"))
  (assert (= (equal-hash hs0) (equal-hash hs1)))
  (assert (equal? hs0 hs1)))

(define (gen:value)
  ((gen:one-of
      gen:char
      (gen:string (random 10))
      (gen:fixnum -10000000 10000000)
      (gen:flonum -10000000.0 10000000.0)
      (gen:list-of (random 5) gen:value))))

(random-seed 1234567)

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 10 (fx1- i)])
      ((fxzero? i))
    (let-values ([(item-a item-b) (apply values (force (gen:list-of-unique 2 gen:value)))])
      (let ([hs (hash-set item-a)])
        (assert (hash-set? hs))
        (assert (= (hash-set-size hs) 1))
        (assert (hash-set-contains? hs item-a))
        (assert (not (hash-set-contains? hs item-b)))))))

(let ([hs (hash-set)])
  (assert (eq? (hash-set-insert hs) hs)))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 100) 2)])
      (let*-values ([(items-a items-b) (partition (lambda (#:item) (zero? (random 2))) (force (gen:list-of-unique size gen:value)))]
                    [(items-a items-b)
                      (cond [(null? items-a) (values (list (car items-b)) (cdr items-b))]
                            [(null? items-b) (values (cdr items-a) (list (car items-a)))]
                            [else (values items-a items-b)])])
        (assert (pair? items-a))
        (assert (pair? items-b))
        (let ([hs (apply hash-set items-a)])
          (assert (hash-set? hs))
          (assert (= (hash-set-size hs) (length items-a)))
          (for-each (lambda (item-a) (assert (hash-set-contains? hs item-a)))
                    items-a)
          (assert (apply hash-set-contains? hs items-a))
          (for-each (lambda (item-b) (assert (not (hash-set-contains? hs item-b))))
                    items-b)
          (assert (not (apply hash-set-contains? hs items-b)))
          (assert (equal? hs (apply hash-set items-a)))
          (assert (not (equal? hs (apply hash-set items-b)))))
        (let ([hs-0 (apply hash-set-insert (apply hash-set items-a) items-b)]
              [hs-1 (apply hash-set-insert (apply hash-set items-b) items-a)])
          (assert (= (hash-set-size hs-0) size))
          (assert (= (hash-set-size hs-1) size))
          (assert (equal? hs-0 hs-1))
          (assert (equal? hs-0 hs-1))
          (assert (= (equal-hash hs-0) (equal-hash hs-1))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let* ([size (+ (random 100) 2)] [items (force (gen:list-of-unique size gen:value))])
      (let*-values ([(items-a items-b) (partition (lambda (#:item) (zero? (random 2))) items)]
                    [(items-a items-b)
                      (cond [(null? items-a) (values (list (car items-b)) (cdr items-b))]
                            [(null? items-b) (values (cdr items-a) (list (car items-a)))]
                            [else (values items-a items-b)])])
        (assert (pair? items-a))
        (assert (pair? items-b))
        (let ([hs-a (apply hash-set items)])
          (assert (= (hash-set-size hs-a) size))
          (let ([hs-b (apply hash-set-insert hs-a items-b)])
            (assert (= (hash-set-size hs-b) size))
            (assert (eq? hs-a hs-b))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let* ([size (+ (random 100) 2)] [items (force (gen:list-of-unique size gen:value))])
      (let ([hs (apply hash-set items)])
        (let ([vs (hash-set->vector hs)])
          (assert (vector? vs))
          (assert (= (vector-length vs) size))
          (vector-for-each
            (lambda (v) (assert (exists (lambda (item) (equal? item v)) items)))
            vs))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let* ([size (+ (random 100) 2)] [items (force (gen:list-of-unique size gen:value))])
      (let ([hs (apply hash-set items)])
        (let ([vs (hash-set->list hs)])
          (assert (list? vs))
          (assert (= (length vs) size))
          (for-each
            (lambda (v) (assert (exists (lambda (item) (equal? item v)) items)))
            vs))))))

(let* ([hs-null (hash-set)] [hs (hash-set-delete hs-null (gen:value))])
  (assert (hash-set? hs))
  (assert (zero? (hash-set-size hs)))
  (assert (eq? hs hs-null)))

(let*  ([x (gen:value)]
        [hs-0 (hash-set x)]
        [hs-1 (hash-set-delete hs-0 x)])
  (assert (hash-set? hs-1))
  (assert (zero? (hash-set-size hs-1)))
  (assert (= (equal-hash hs-1) (equal-hash (hash-set)))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let* ([size (+ (random 100) 2)] [items (force (gen:list-of-unique size gen:value))])
      (let*-values ([(items-a items-b) (partition (lambda (#:item) (zero? (random 2))) items)]
                    [(items-a items-b)
                      (cond [(null? items-a) (values (list (car items-b)) (cdr items-b))]
                            [(null? items-b) (values (cdr items-a) (list (car items-a)))]
                            [else (values items-a items-b)])])
        (assert (pair? items-a))
        (assert (pair? items-b))
        (let ([hs (apply hash-set items)])
          (let ([hs-a0 (apply hash-set items-a)]
                [hs-b0 (apply hash-set items-b)])
            (let ([hs-a1 (apply hash-set-delete hs items-b)]
                  [hs-b1 (apply hash-set-delete hs items-a)])
              (assert (hash-set? hs-a1))
              (assert (hash-set? hs-b1))
              (assert (= (hash-set-size hs-a1) (length items-a)))
              (assert (= (hash-set-size hs-b1) (length items-b)))
              (assert (equal? hs-a0 hs-a1))
              (assert (equal? hs-b0 hs-b1))
              (assert (= (equal-hash hs-a0) (equal-hash hs-a1)))
              (assert (= (equal-hash hs-b0) (equal-hash hs-b1))))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([size (+ (random 100) 2)])
      (let*-values ([(items-a items-b) (partition (lambda (#:item) (zero? (random 2))) (force (gen:list-of-unique size gen:value)))]
                    [(items-a items-b)
                      (cond [(null? items-a) (values (list (car items-b)) (cdr items-b))]
                            [(null? items-b) (values (cdr items-a) (list (car items-a)))]
                            [else (values items-a items-b)])])
        (assert (pair? items-a))
        (assert (pair? items-b))
        (let*  ([hs-0 (apply hash-set items-a)]
                [hs-1 (apply hash-set-delete hs-0 items-b)])
          (assert (eq? hs-0 hs-1)))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([items (force (gen:list-of-unique (random 300) gen:value))])
      (let*-values ([(items-a items-b) (partition (lambda (#:item) (zero? (random 2))) items)]
                    [(items-c items-d) (partition (lambda (#:item) (zero? (random 2))) items-a)]
                    [(items-e items-f) (partition (lambda (#:item) (zero? (random 2))) items-b)])
        (assert (=  (equal-hash (hash-set-union (apply hash-set items-c) (apply hash-set items-d)))
                    (equal-hash (apply hash-set items-a))))
        (assert (=  (equal-hash (hash-set-union (apply hash-set items-c) (apply hash-set items-e) (apply hash-set items-a)))
                    (equal-hash (hash-set-union (apply hash-set items-e) (apply hash-set items-a)))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let*  ([items (force (gen:list-of-unique (random 100) gen:value))]
            [numbers (filter number? items)])
      (assert (=  (equal-hash (apply hash-set numbers))
                  (equal-hash (hash-set-fold (apply hash-set items) (hash-set) (lambda (acc x) (if (number? x) (hash-set-insert acc x) acc)))))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([items  (append (force (gen:list-of (random 50) (gen:flonum -10000000.0 10000000.0)))
                          (cons (force (gen:fixnum -10000000 10000000))
                                (force (gen:list-of (random 50) (gen:flonum -10000000.0 10000000.0)))))])
      (let ([hs (apply hash-set items)])
        (assert (hash-set-exists hs fixnum?))
        (assert (hash-set-for-all hs number?))
        (assert (not (hash-set-exists hs string?)))
        (assert (not (hash-set-for-all hs flonum?)))))))

(let ([xs '()])
  (hash-set-for-each (hash-set 1 2 3)
    (lambda (x)
      (set! xs (cons x xs))))
  (assert (= (length xs) 3))
  (assert (= (length (filter (lambda (x) (memq x '(1 2 3))) xs)) 3)))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let* ([i (+ 2 (random 1000))] [hs (hash-set i)])
      (assert (not (hash-set-contains? hs (* -1 (add1 i)))))
      (assert (not (hash-set-contains? hs (integer->char i))))
      (assert (hash-set-contains? hs i)))
    (let* ([i (+ 2 (random 1000))] [hs (hash-set i (* -1 (add1 i)))])
      (assert (hash-set-contains? hs (* -1 (add1 i))))
      (assert (not (hash-set-contains? hs (integer->char i))))
      (assert (hash-set-contains? hs i)))
    (let* ([i (+ 2 (random 1000))] [hs (hash-set (* -1 (add1 i)) (integer->char i) (* -1 (add1 i)))])
      (assert (hash-set-contains? hs (* -1 (add1 i))))
      (assert (hash-set-contains? hs (integer->char i)))
      (assert (not (hash-set-contains? hs i)))
      (let ([hs (hash-set-delete hs (* -1 (add1 i)))])
        (assert (not (hash-set-contains? hs (* -1 (add1 i)))))
        (assert (hash-set-contains? hs (integer->char i)))
        (assert (not (hash-set-contains? hs i))))
      (let ([hs (hash-set-delete hs i)])
        (assert (hash-set-contains? hs (* -1 (add1 i))))
        (assert (hash-set-contains? hs (integer->char i)))
        (assert (not (hash-set-contains? hs i)))))))

(parameterize ([random-seed (+ 1000 (random 1000000))])
  (do ([i 100 (fx1- i)])
      ((fxzero? i))
    (let ([v0 (+ 2 (random 1000))])
      (let ([v1 (* -1 (add1 v0))]
            [v2 (integer->char v0)])
        (let ([hs (hash-set v0)])
          (assert (= (hash-set-size hs) 1))
          (assert (hash-set-contains? hs v0))
          (assert (not (hash-set-contains? hs v1)))
          (assert (not (hash-set-contains? hs v2))))
        (assert (not (equal? (hash-set v0 v1) (hash-set v0 v2))))
        (assert (not (equal? (hash-set v0 v1) (hash-set v2 v0))))
        (let ([hs0 (hash-set v0 v1 v2)]
              [hs1 (hash-set v1 v0 v2)]
              [hs2 (hash-set v1 v2 v0)]
              [hs3 (hash-set v2 v1 v0)]
              [hs4 (hash-set v2 v0 v1)])
          (assert (= 3  (hash-set-size hs0)
                        (hash-set-size hs1)
                        (hash-set-size hs2)
                        (hash-set-size hs3)
                        (hash-set-size hs4)))
          (assert (=  (equal-hash hs0)
                      (equal-hash hs1)
                      (equal-hash hs2)
                      (equal-hash hs3)
                      (equal-hash hs4))))))))

(assert (equal? (hash-set-exists (hash-set 1 2 3 4) (lambda (x) (and (= x 2) "hello")))
                "hello"))
