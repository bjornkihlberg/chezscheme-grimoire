#!chezscheme

(import (chezscheme)
        (unification types)
        (hash-set)
        (hash-map)
        (prefix (unification core) core:)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(assert (string=? (format "~s" pair-type)
                  "#<type opaque pair>"))

(assert (string=? (format "~s" symbol-type)
                  "#<type opaque symbol>"))

(assert (string=? (format "~s" char-type)
                  "#<type opaque char>"))

(assert (string=? (format "~s" positive-float-type)
                  "#<type opaque positive-float>"))

(assert (string=? (format "~s" negative-float-type)
                  "#<type opaque negative-float>"))

(assert (string=? (format "~s" positive-integer-type)
                  "#<type opaque positive-integer>"))

(assert (string=? (format "~s" negative-integer-type)
                  "#<type opaque negative-integer>"))

(assert (string=? (format "~s" (generic-vector-type))
                  "#<type vector>"))

(assert (string=? (format "~s" (generic-vector-type 77))
                  "#<type vector 77>"))

(assert (string=? (format "~s" (bytevector-type))
                  "#<type bytevector>"))

(assert (string=? (format "~s" (bytevector-type 99))
                  "#<type bytevector 99>"))

(assert (string=? (format "~s" (fxvector-type))
                  "#<type fxvector>"))

(assert (string=? (format "~s" (fxvector-type 13))
                  "#<type fxvector 13>"))

(assert (string=? (format "~s" (flvector-type))
                  "#<type flvector>"))

(assert (string=? (format "~s" (flvector-type 0))
                  "#<type flvector 0>"))

(assert (string=? (format "~s" (make-hash-set-type (hash-map '["huey" . #t]  '["dewey" . #t]  '[louie . #f])))
                  "#<type hash-set [louie #f] [\"huey\" #t] [\"dewey\" #t]>"))

(assert (string=? (format "~s" (make-hash-map-type (hash-map '["huey" . #t]  '["dewey" . #t]  '[louie . #f])))
                  "#<type hash-map [louie #f] [\"huey\" #t] [\"dewey\" #t]>"))

(assert (string=? (format "~s" truthy-type)
                  "#<type truthy>"))

(random-seed 1234567)

(define (gen:program instructions)
  (let ([gen:instructions (apply gen:shuffle instructions)])
    (lambda ()
      (fold-left
        (lambda (program instruction) (lambda (state) (instruction (program state))))
        (lambda (state) state)
        (force gen:instructions)))))

(define-record-type my-type
  [parent core:type]
  [protocol (lambda (new) (new))])

(define test-type (make-my-type))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'default-type-predicate))
            (assert (equal? (condition-message e) "unknown type ~s"))
            (assert (equal? (condition-irritants e) (list test-type)))]
          [else (raise e)])
  (default-type-predicate test-type 55)
  (assert #f))

(define gen:symbol (apply gen:elem-of (map (~~> (gensym "sym")) (iota 50))))

(define (gen:pair) (cons (force gen:base-type-value) (force gen:base-type-value)))

(define gen:positive-float (gen:flonum 0.001 1000.0))
(define gen:negative-float (gen:flonum -1000.0 -0.001))
(define gen:positive-integer (gen:fixnum 1 1000))
(define gen:negative-integer (gen:fixnum -1000 -1))

(define gen:base-type-value
  (gen:one-of
    gen:pair
    gen:symbol
    gen:char
    (gen:string 5)
    gen:positive-float
    gen:negative-float
    gen:positive-integer
    gen:negative-integer))

(define (gen:generic-vector n)
  (lambda () (list->vector (force (gen:list-of n gen:base-type-value)))))

(define (gen:fxvector n)
  (lambda () (list->fxvector (force (gen:list-of n (gen:fixnum -1000 1000))))))

(define (gen:flvector n)
  (lambda () (list->flvector (force (gen:list-of n (gen:flonum -1000.0 1000.0))))))

(define (gen:bytevector n)
  (lambda () (u8-list->bytevector (force (gen:list-of n (gen:fixnum 0 256))))))

(define (gen:base-type> type)
  (cond [(eq? type pair-type) gen:pair]
        [(eq? type symbol-type) gen:symbol]
        [(eq? type char-type) gen:char]
        [(eq? type string-type) (gen:string 5)]
        [(eq? type positive-float-type) gen:positive-float]
        [(eq? type negative-float-type) gen:negative-float]
        [(eq? type positive-integer-type) gen:positive-integer]
        [(eq? type negative-integer-type) gen:negative-integer]
        [(vector-type? type)
          (case (vector-type-label type)
            [generic (lambda () (force (gen:generic-vector (or (vector-type-size type) (random 5)))))]
            [fixnum (lambda () (force (gen:fxvector (or (vector-type-size type) (random 5)))))]
            [flonum (lambda () (force (gen:flvector (or (vector-type-size type) (random 5)))))]
            [byte (lambda () (force (gen:bytevector (or (vector-type-size type) (random 5)))))]
            [else (assert #f)])]
        [else (assert #f)]))

(define (gen:base-type/> type)
  (cond [(eq? type pair-type)
          (gen:one-of
            gen:symbol
            gen:char
            (gen:string 5)
            gen:positive-float
            gen:negative-float
            gen:positive-integer
            gen:negative-integer)]
        [(eq? type symbol-type)
          (gen:one-of
            gen:pair
            gen:char
            (gen:string 5)
            gen:positive-float
            gen:negative-float
            gen:positive-integer
            gen:negative-integer)]
        [(eq? type char-type)
          (gen:one-of
            gen:pair
            gen:symbol
            (gen:string 5)
            gen:positive-float
            gen:negative-float
            gen:positive-integer
            gen:negative-integer)]
        [(eq? type string-type)
          (gen:one-of
            gen:pair
            gen:symbol
            gen:char
            gen:positive-float
            gen:negative-float
            gen:positive-integer
            gen:negative-integer)]
        [(eq? type positive-float-type)
          (gen:one-of
            gen:pair
            gen:symbol
            gen:char
            (gen:string 5)
            gen:negative-float
            gen:positive-integer
            gen:negative-integer)]
        [(eq? type negative-float-type)
          (gen:one-of
            gen:pair
            gen:symbol
            gen:char
            (gen:string 5)
            gen:positive-float
            gen:negative-integer
            gen:negative-integer)]
        [(eq? type positive-integer-type)
          (gen:one-of
            gen:pair
            gen:symbol
            gen:char
            (gen:string 5)
            gen:positive-float
            gen:negative-float
            gen:negative-integer)]
        [(eq? type negative-integer-type)
          (gen:one-of
            gen:pair
            gen:symbol
            gen:char
            (gen:string 5)
            gen:positive-float
            gen:negative-float
            gen:positive-integer)]
        [(vector-type? type)
          (gen:one-of
            gen:base-type-value
            (case (vector-type-label type)
              [generic
                (gen:one-of
                  (and (vector-type-size type) (lambda () (force (gen:generic-vector (+ (vector-type-size type) 1 (random 3))))))
                  (and (vector-type-size type) (fxpositive? (vector-type-size type))
                    (lambda () (force (gen:generic-vector (max (- (vector-type-size type) 1 (random 3)) 0)))))
                  (lambda () (force (gen:fxvector (random 5))))
                  (lambda () (force (gen:flvector (random 5))))
                  (lambda () (force (gen:bytevector (random 5)))))]
              [fixnum
                (gen:one-of
                  (and (vector-type-size type) (lambda () (force (gen:fxvector (+ (vector-type-size type) 1 (random 3))))))
                  (and (vector-type-size type) (fxpositive? (vector-type-size type))
                    (lambda () (force (gen:fxvector (max (- (vector-type-size type) 1 (random 3)) 0)))))
                  (lambda () (force (gen:generic-vector (random 5))))
                  (lambda () (force (gen:flvector (random 5))))
                  (lambda () (force (gen:bytevector (random 5)))))]
              [flonum
                (gen:one-of
                  (and (vector-type-size type) (lambda () (force (gen:flvector (+ (vector-type-size type) 1 (random 3))))))
                  (and (vector-type-size type) (fxpositive? (vector-type-size type))
                    (lambda () (force (gen:flvector (max (- (vector-type-size type) 1 (random 3)) 0)))))
                  (lambda () (force (gen:fxvector (random 5))))
                  (lambda () (force (gen:generic-vector (random 5))))
                  (lambda () (force (gen:bytevector (random 5)))))]
              [byte
                (gen:one-of
                  (and (vector-type-size type) (lambda () (force (gen:bytevector (+ (vector-type-size type) 1 (random 3))))))
                  (and (vector-type-size type) (fxpositive? (vector-type-size type))
                    (lambda () (force (gen:bytevector (max (- (vector-type-size type) 1 (random 3)) 0)))))
                  (lambda () (force (gen:fxvector (random 5))))
                  (lambda () (force (gen:flvector (random 5))))
                  (lambda () (force (gen:generic-vector (random 5)))))]
              [else (assert #f)]))]
        [else (assert #f)]))

(define gen:opaque-type
  (gen:elem-of
    pair-type
    symbol-type
    char-type
    string-type
    positive-float-type
    negative-float-type
    positive-integer-type
    negative-integer-type))

(define (gen:type=/= type)
  (cond [(eq? type pair-type)
          (gen:one-of
            (gen:elem-of
              symbol-type
              char-type
              string-type
              positive-float-type
              negative-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type symbol-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              char-type
              string-type
              positive-float-type
              negative-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type char-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              string-type
              positive-float-type
              negative-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type string-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              char-type
              positive-float-type
              negative-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type positive-float-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              char-type
              string-type
              negative-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type negative-float-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              char-type
              string-type
              positive-float-type
              positive-integer-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type positive-integer-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              char-type
              string-type
              positive-float-type
              negative-float-type
              negative-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(eq? type negative-integer-type)
          (gen:one-of
            (gen:elem-of
              pair-type
              symbol-type
              char-type
              string-type
              positive-float-type
              negative-float-type
              positive-integer-type)
            (gen:vector-type)
            (gen:vector-type #f))]
        [(vector-type? type)
          (gen:one-of
            gen:opaque-type
            (case (vector-type-label type)
              [generic
                (gen:one-of
                  (and (vector-type-size type) (lambda () (generic-vector-type (fx+ (vector-type-size type) 1 (random 5)))))
                  (lambda () (bytevector-type))
                  (lambda () (bytevector-type #f))
                  (lambda () (fxvector-type))
                  (lambda () (fxvector-type #f))
                  (lambda () (flvector-type))
                  (lambda () (flvector-type #f)))]
              [fixnum
                (gen:one-of
                  (and (vector-type-size type) (lambda () (fxvector-type (fx+ (vector-type-size type) 1 (random 5)))))
                  (lambda () (bytevector-type))
                  (lambda () (bytevector-type #f))
                  (lambda () (generic-vector-type))
                  (lambda () (generic-vector-type #f))
                  (lambda () (flvector-type))
                  (lambda () (flvector-type #f)))]
              [flonum
                (gen:one-of
                  (and (vector-type-size type) (lambda () (flvector-type (fx+ (vector-type-size type) 1 (random 5)))))
                  (lambda () (bytevector-type))
                  (lambda () (bytevector-type #f))
                  (lambda () (fxvector-type))
                  (lambda () (fxvector-type #f))
                  (lambda () (generic-vector-type))
                  (lambda () (generic-vector-type #f)))]
              [byte
                (gen:one-of
                  (and (vector-type-size type) (lambda () (bytevector-type (fx+ (vector-type-size type) 1 (random 5)))))
                  (lambda () (generic-vector-type))
                  (lambda () (generic-vector-type #f))
                  (lambda () (fxvector-type))
                  (lambda () (fxvector-type #f))
                  (lambda () (flvector-type))
                  (lambda () (flvector-type #f)))]
              [else (assert #f)]))]
        [else (assert #f)]))

(define gen:vector-type
  (case-lambda
    [()
      (gen:one-of
        (lambda () (generic-vector-type))
        (lambda () (bytevector-type))
        (lambda () (fxvector-type))
        (lambda () (flvector-type)))]
    [(size)
      (gen:one-of
        (lambda () (generic-vector-type (or size (random 5))))
        (lambda () (bytevector-type (or size (random 5))))
        (lambda () (fxvector-type (or size (random 5))))
        (lambda () (flvector-type (or size (random 5)))))]))

(define gen:base-type
  (gen:one-of
    gen:opaque-type
    (gen:vector-type)
    (lambda () (force (gen:vector-type (force (gen:fixnum 0 10)))))))

(do ((i 0 (fx1+ i)))
    ((fx>= i 100))
  (let ([t (force gen:opaque-type)])
    (assert (default-type-predicate t (force (gen:base-type> t))))
    (assert (not (default-type-predicate t (force (gen:base-type/> t)))))))

(do ((i 0 (fx1+ i)))
    ((fx>= i 100))
  (let ([t (force (gen:vector-type))])
    (assert (default-type-predicate t (force (gen:base-type> t))))
    (assert (not (default-type-predicate t (force (gen:base-type/> t))))))
  (let ([t (force (gen:vector-type (random 5)))])
    (assert (default-type-predicate t (force (gen:base-type> t))))
    (assert (not (default-type-predicate t (force (gen:base-type/> t)))))))

(do ((i 0 (fx1+ i)))
    ((fx>= i 100))
  (let*  ([t0 (force gen:base-type)]
          [t1 (force (gen:type=/= t0))])
    (assert (equal? (default-type-unifier t0 t0) t0))
    (assert (not (default-type-unifier t0 t1)))))

(do ((i 0 (fx1+ i)))
    ((fx>= i 100))
  (let ([t (force gen:opaque-type)])
    (assert (equal? (default-type-unifier t t) t))))

(do ((i 0 (fx1+ i)))
    ((fx>= i 100))
  (let ([t0 (generic-vector-type)]
        [t1 (generic-vector-type (random 5))])
    (assert (equal? (default-type-unifier t0 t1) t1))
    (assert (equal? (default-type-unifier t1 t0) t1))
    (assert (equal? (default-type-unifier t0 t0) t0))
    (assert (equal? (default-type-unifier t1 t1) t1)))
  (let ([t0 (bytevector-type)]
        [t1 (bytevector-type (random 5))])
    (assert (equal? (default-type-unifier t0 t1) t1))
    (assert (equal? (default-type-unifier t1 t0) t1))
    (assert (equal? (default-type-unifier t0 t0) t0))
    (assert (equal? (default-type-unifier t1 t1) t1)))
  (let ([t0 (fxvector-type)]
        [t1 (fxvector-type (random 5))])
    (assert (equal? (default-type-unifier t0 t1) t1))
    (assert (equal? (default-type-unifier t1 t0) t1))
    (assert (equal? (default-type-unifier t0 t0) t0))
    (assert (equal? (default-type-unifier t1 t1) t1)))
  (let ([t0 (flvector-type)]
        [t1 (flvector-type (random 5))])
    (assert (equal? (default-type-unifier t0 t1) t1))
    (assert (equal? (default-type-unifier t1 t0) t1))
    (assert (equal? (default-type-unifier t0 t0) t0))
    (assert (equal? (default-type-unifier t1 t1) t1))))

(assert (default-type-predicate
          (make-union-type
            (hash-set)
            (hash-set 1 2 3 4 'a 'b 'c))
          3))

(assert (not  (default-type-predicate
                (make-union-type
                  (hash-set)
                  (hash-set 1 2 3 4 'a 'b 'c))
                5)))

(assert (default-type-predicate
          (make-union-type
            (hash-set positive-integer-type)
            (hash-set -4 -3 'a 'b 'c))
          5))

(assert (not  (default-type-predicate
                (make-union-type
                  (hash-set positive-float-type string-type (generic-vector-type))
                  (hash-set -4 -3 'a 'b 'c))
                5)))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type))
                    (hash-set -4 -3 'a 'b 'c))
                  positive-float-type)
                positive-float-type))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set string-type (generic-vector-type))
                    (hash-set -4 -3 'a 'b 'c))
                  positive-float-type)
                #f))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type))
                    (hash-set -4 -3 'a 'b 'c))
                  negative-integer-type)
                (make-union-type
                  (hash-set)
                  (hash-set -4 -3))))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set string-type (generic-vector-type))
                    (hash-set -4 'b 'c))
                  positive-float-type)
                #f))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set string-type (generic-vector-type))
                    (hash-set -4 'b 'c))
                  string-type)
                string-type))

(assert (equal? (default-type-unifier
                  (generic-vector-type 6)
                  (make-union-type
                    (hash-set string-type (generic-vector-type))
                    (hash-set -4 'b 'c)))
                (generic-vector-type 6)))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set (generic-vector-type))
                    (hash-set "huey" "dewey" -4 'b 'c))
                  string-type)
                (make-union-type
                  (hash-set)
                  (hash-set "huey" "dewey"))))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set string-type (generic-vector-type) negative-float-type)
                    (hash-set #t -4 7.0 'b 'c))
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                    (hash-set -4 -3 'a 'c -3.14)))
                (make-union-type
                  (hash-set string-type (generic-vector-type 6) (generic-vector-type 3))
                  (hash-set -4 7.0 'c -3.14))))

(assert (equal? (default-type-unifier
                  (make-union-type
                    (hash-set (generic-vector-type))
                    (hash-set "huey" "dewey" -4 'b 'c))
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type 6))
                    (hash-set -4 -3 'a 'c)))
                (make-union-type
                  (hash-set (generic-vector-type 6))
                  (hash-set "huey" "dewey" -4 'c))))

(assert (string=? (format "~s"
                    (make-union-type
                      (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                      (hash-set -4 -3 'a 'c -3.14)))
                  "#<type union #<type opaque string> #<type opaque positive-float> #<type vector 6> #<type vector 3> a -3 c -4 -3.14>"))

(assert (=  (equal-hash
              (make-union-type
                (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                (hash-set -4 -3 'a 'c -3.14)))
            (equal-hash
              (make-union-type
                (hash-set string-type positive-float-type (generic-vector-type 6) (generic-vector-type 3))
                (hash-set -4 -3 'a 'c -3.14)))))

(assert (not (= (equal-hash
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                    (hash-set -4 -3 'a 'c -3.14)))
                (equal-hash
                  (make-union-type
                    (hash-set positive-float-type (generic-vector-type 6) (generic-vector-type 3))
                    (hash-set -4 -3 'a 'c -3.14))))))

(assert (not (= (equal-hash
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                    (hash-set -4 -3 'a 'c -3.14)))
                (equal-hash
                  (make-union-type
                    (hash-set positive-float-type string-type (generic-vector-type 6) (generic-vector-type 3))
                    (hash-set -4 -3 'a 'c))))))

(assert (equal? (union-of 4 positive-integer-type)
                positive-integer-type))

(assert (equal? (union-of -4 7 "hello" #\a #\b #\c positive-integer-type char-type)
                (make-union-type
                  (hash-set positive-integer-type char-type)
                  (hash-set -4 "hello"))))

(assert (equal? (union-of "hello" positive-integer-type 4 (generic-vector-type 6) (generic-vector-type 3) (generic-vector-type) (generic-vector-type 7))
                (make-union-type
                  (hash-set positive-integer-type (generic-vector-type))
                  (hash-set "hello"))))

(assert (equal? (union-of (union-of "hello" positive-integer-type 4 (generic-vector-type 6)) (fxvector-type 6) (generic-vector-type 6) (generic-vector-type 3) (generic-vector-type) (generic-vector-type 7))
                (make-union-type
                  (hash-set positive-integer-type (generic-vector-type) (fxvector-type 6))
                  (hash-set "hello"))))

(assert (equal? (union-of
                  (make-union-type
                    (hash-set (flvector-type 6) (flvector-type 3) (bytevector-type 2) (bytevector-type 2) (bytevector-type 3))
                    (hash-set 3 4 5))
                  (make-union-type
                    (hash-set (flvector-type) (bytevector-type 2))
                    (hash-set 2 3 4)))
                (make-union-type
                  (hash-set (flvector-type) (bytevector-type 2) (bytevector-type 3))
                  (hash-set 2 3 4 5))))

(assert (equal? (union-of
                  (make-union-type
                    (hash-set (fxvector-type 6) (fxvector-type 3) (bytevector-type 2) (bytevector-type 2) (bytevector-type 3))
                    (hash-set 3 4 5))
                  (make-union-type
                    (hash-set (fxvector-type) (bytevector-type 2))
                    (hash-set 2 3 4))
                  (make-union-type
                    (hash-set (bytevector-type) positive-integer-type)
                    (hash-set)))
                (make-union-type
                  (hash-set (fxvector-type) (bytevector-type) positive-integer-type)
                  (hash-set))))

(assert (equal? (default-type-predicate
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-set 'a 'c 'd 'e))
                #t))

(assert (equal? (default-type-predicate
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-set 'c 'd 'e))
                #f))

(assert (equal? (default-type-predicate
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-set 'a 'b 'c 'd 'e))
                #f))

(assert (equal? (default-type-unifier
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (make-hash-set-type (hash-map '[c . #t] '[e . #f])))
                (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t] '[e . #f]))))

(assert (equal? (default-type-unifier
                  (make-hash-set-type (hash-map '[c . #t] '[e . #f]))
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t] '[e . #f]))))

(assert (equal? (default-type-unifier
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (make-hash-set-type (hash-map '[c . #f] '[e . #f])))
                #f))

(assert (equal? (default-type-unifier
                  (make-hash-set-type (hash-map '[c . #f] '[e . #f]))
                  (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                #f))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (make-hash-set-type (hash-map '[a . #t] '[c . #t] '[d . #f] '[e . #f])))
                (make-hash-set-type (hash-map '[a . #t] '[c . #t]))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (make-hash-set-type (hash-map '[a . #t] '[c . #t] '[d . #f] '[e . #f]))
                          (make-hash-set-type (hash-map '[a . #t] '[d . #t] '[f . #t])))
                (make-hash-set-type (hash-map '[a . #t]))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (hash-set 'a 'b 'c 'd 'e))
                (make-union-type
                  (hash-set (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                  (hash-set (hash-set 'a 'b 'c 'd 'e)))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t]))
                          (hash-set 'a 'b 'c 'd 'e))
                (make-hash-set-type (hash-map '[a . #t]))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[f . #t]))
                          (hash-set 'a 'b 'c 'd 'e))
                (make-union-type
                  (hash-set (make-hash-set-type (hash-map '[a . #t] '[f . #t])))
                  (hash-set (hash-set 'a 'b 'c 'd 'e)))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[f . #f]))
                          (hash-set 'a 'b 'c 'd 'e))
                (make-hash-set-type (hash-map '[a . #t] '[f . #f]))))

(assert (equal? (union-of (make-hash-set-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (hash-set 'a 'b 'c 'd 'e)
                          (make-hash-set-type (hash-map '[a . #t] '[b . #t] '[c . #t] '[d . #t])))
                (make-hash-set-type (hash-map '[a . #t] '[c . #t] '[d . #t]))))

(assert (equal? (default-type-predicate
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-map '[a . 1] '[c . 2] '[d . 3] '[e . 4]))
                #t))

(assert (equal? (default-type-predicate
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-map '[c . 1] '[d . 2] '[e . 3]))
                #f))

(assert (equal? (default-type-predicate
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5]))
                #f))

(assert (equal? (default-type-unifier
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (make-hash-map-type (hash-map '[c . #t] '[e . #f])))
                (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t] '[e . #f]))))

(assert (equal? (default-type-unifier
                  (make-hash-map-type (hash-map '[c . #t] '[e . #f]))
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t] '[e . #f]))))

(assert (equal? (default-type-unifier
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                  (make-hash-map-type (hash-map '[c . #f] '[e . #f])))
                #f))

(assert (equal? (default-type-unifier
                  (make-hash-map-type (hash-map '[c . #f] '[e . #f]))
                  (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                #f))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (make-hash-map-type (hash-map '[a . #t] '[c . #t] '[d . #f] '[e . #f])))
                (make-hash-map-type (hash-map '[a . #t] '[c . #t]))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (make-hash-map-type (hash-map '[a . #t] '[c . #t] '[d . #f] '[e . #f]))
                          (make-hash-map-type (hash-map '[a . #t] '[d . #t] '[f . #t])))
                (make-hash-map-type (hash-map '[a . #t]))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5]))
                (make-union-type
                  (hash-set (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t])))
                  (hash-set (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5])))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t]))
                          (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5]))
                (make-hash-map-type (hash-map '[a . #t]))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[f . #t]))
                          (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5]))
                (make-union-type
                  (hash-set (make-hash-map-type (hash-map '[a . #t] '[f . #t])))
                  (hash-set (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5])))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[f . #f]))
                          (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5]))
                (make-hash-map-type (hash-map '[a . #t] '[f . #f]))))

(assert (equal? (union-of (make-hash-map-type (hash-map '[a . #t] '[b . #f] '[c . #t] '[d . #t]))
                          (hash-map '[a . 1] '[b . 2] '[c . 3] '[d . 4] '[e . 5])
                          (make-hash-map-type (hash-map '[a . #t] '[b . #t] '[c . #t] '[d . #t])))
                (make-hash-map-type (hash-map '[a . #t] '[c . #t] '[d . #t]))))

(define-record-type my-record1
  [fields field])

(record-type-hash-procedure (record-type-descriptor my-record1)
  (lambda (r hash) (hash (my-record1-field r))))

(record-type-equal-procedure (record-type-descriptor my-record1)
  (lambda (a b e?) (e? (my-record1-field a) (my-record1-field b))))

(assert (string=? (format "~s" (make-rtd-type (record-type-descriptor my-record1)))
                  "#<type rtd #:my-record1>"))

(define-record-type my-record2
  [fields field])

(record-type-hash-procedure (record-type-descriptor my-record2)
  (lambda (r hash) (hash (my-record2-field r))))

(record-type-equal-procedure (record-type-descriptor my-record2)
  (lambda (a b e?) (e? (my-record2-field a) (my-record2-field b))))

(assert (equal? (default-type-predicate (make-rtd-type (record-type-descriptor my-record2))
                                        (make-my-record2 1337))
                #t))

(assert (equal? (default-type-predicate (make-rtd-type (record-type-descriptor my-record1))
                                        (make-my-record1 1337))
                #t))

(assert (equal? (default-type-predicate (make-rtd-type (record-type-descriptor my-record1))
                                        (make-my-record2 1337))
                #f))

(assert (equal? (default-type-predicate (make-rtd-type (record-type-descriptor my-record2))
                                        (make-my-record1 1337))
                #f))

(assert (equal? (default-type-unifier (make-rtd-type (record-type-descriptor my-record1))
                                      (make-rtd-type (record-type-descriptor my-record1)))
                (make-rtd-type (record-type-descriptor my-record1))))

(assert (equal? (default-type-unifier (make-rtd-type (record-type-descriptor my-record2))
                                      (make-rtd-type (record-type-descriptor my-record2)))
                (make-rtd-type (record-type-descriptor my-record2))))

(assert (equal? (default-type-unifier (make-rtd-type (record-type-descriptor my-record1))
                                      (make-rtd-type (record-type-descriptor my-record2)))
                #f))

(assert (equal? (default-type-unifier (make-rtd-type (record-type-descriptor my-record2))
                                      (make-rtd-type (record-type-descriptor my-record1)))
                #f))

(assert (equal? (union-of (make-rtd-type (record-type-descriptor my-record1))
                          (make-rtd-type (record-type-descriptor my-record1))
                          (make-my-record1 1337))
                (make-rtd-type (record-type-descriptor my-record1))))

(assert (equal? (union-of (make-rtd-type (record-type-descriptor my-record2))
                          (make-rtd-type (record-type-descriptor my-record2))
                          (make-my-record2 1337))
                (make-rtd-type (record-type-descriptor my-record2))))

(assert (equal? (union-of (make-rtd-type (record-type-descriptor my-record1))
                          (make-rtd-type (record-type-descriptor my-record2))
                          (make-my-record2 1337)
                          (make-my-record2 42))
                (make-union-type
                  (hash-set (make-rtd-type (record-type-descriptor my-record1))
                            (make-rtd-type (record-type-descriptor my-record2)))
                  (hash-set))))

(assert (equal? (union-of (make-rtd-type (record-type-descriptor my-record1))
                          (make-my-record2 1337)
                          (make-my-record2 42))
                (make-union-type
                  (hash-set (make-rtd-type (record-type-descriptor my-record1)))
                  (hash-set (make-my-record2 1337)
                            (make-my-record2 42)))))

(assert (equal? (union-of truthy-type
                          (make-my-record2 1337)
                          (make-my-record2 42)
                          positive-integer-type
                          #t
                          string-type
                          "hello")
                truthy-type))

(assert (equal? (union-of truthy-type
                          (make-my-record2 1337)
                          #f
                          (make-my-record2 42)
                          positive-integer-type
                          #t
                          string-type
                          "hello")
                (make-union-type
                  (hash-set truthy-type)
                  (hash-set #f))))

(assert (equal? (default-type-unifier truthy-type
                                      truthy-type)
                truthy-type))

(assert (equal? (default-type-unifier truthy-type
                                      positive-integer-type)
                positive-integer-type))

(assert (equal? (default-type-unifier positive-integer-type
                                      truthy-type)
                positive-integer-type))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set truthy-type)
                                        (hash-set #f)))
                truthy-type))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set)
                                        (hash-set #f "huey" 'dewey)))
                (make-union-type
                  (hash-set)
                  (hash-set "huey" 'dewey))))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set positive-integer-type
                                                  negative-integer-type)
                                        (hash-set #f "huey" 'dewey)))
                (make-union-type
                  (hash-set positive-integer-type
                            negative-integer-type)
                  (hash-set "huey" 'dewey))))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set positive-integer-type)
                                        (hash-set #f)))
                positive-integer-type))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set positive-integer-type
                                                  negative-integer-type)
                                        (hash-set #f)))
                (make-union-type
                  (hash-set positive-integer-type
                            negative-integer-type)
                  (hash-set))))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set)
                                        (hash-set #f "huey" 'dewey)))
                (make-union-type
                  (hash-set)
                  (hash-set "huey" 'dewey))))

(assert (equal? (default-type-unifier (make-union-type
                                        (hash-set truthy-type)
                                        (hash-set #f))
                                      truthy-type)
                truthy-type))

(assert (equal? (default-type-unifier truthy-type
                                      (make-union-type
                                        (hash-set negative-integer-type string-type symbol-type)
                                        (hash-set 1 2 3)))
                (make-union-type
                  (hash-set negative-integer-type string-type symbol-type)
                  (hash-set 1 2 3))))
