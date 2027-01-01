#!chezscheme

(import (chezscheme)
        (static-analysis type-checker simple)
        (hash-map)
        (hash-set)
        (tests generator)
        (only (utilities) ~> ~~>)
        (dbg))

(random-seed 1234567)

(assert (state? (:> Int Int)))
(assert (state? (:> Float Float)))
(assert (not (:> Int Float)))
(assert (not (:> Float Int)))

(define (OpaqueContainer items) (make-data-type '#:OpaqueContainer (vector items)))

(assert (state? (:> (OpaqueContainer Int) (OpaqueContainer Int))))
(assert (not (:> (OpaqueContainer Int) (OpaqueContainer Float))))

(define (Map keys items) (make-data-type '#:OpaqueContainer (vector keys) (vector items)))

(assert (state? (:> (Map Int String) (Map Int String))))
(assert (not (:> (Map Int String) (Map Int Float))))
(assert (not (:> (Map Char String) (Map Int String))))

(assert (state? (:> (make-universal-type '(type) (lambda (x) x)) (make-universal-type '(type) (lambda (x) x)))))
(assert (state? (:> Int (make-universal-type '(type) (lambda (x) x)))))
(assert (not (:> (make-universal-type '(type) (lambda (x) x)) Int)))

(define (Pair a b) (make-data-type '#:Pair (vector a b)))

(assert (state? (:> (Pair Int Int)
                    (make-universal-type '(type) (lambda (x) (Pair x x))))))

(assert (state? (:> (Pair Int Int)
                    (make-universal-type '(type type) (lambda (x y) (Pair x y))))))

(assert (state? (:> (Pair Int Float)
                    (make-universal-type '(type type) (lambda (x y) (Pair x y))))))

(assert (not  (:> (Pair Int Float)
                  (make-universal-type '(type) (lambda (x) (Pair x x))))))

(assert (state? (:> (Map (Pair Int Int) Float)
                    (make-universal-type '(type) (lambda (x) (Map (Pair x x) Float))))))

(assert (state? (:> (make-universal-type '(type) (lambda (x) (Pair x x)))
                    (make-universal-type '(type) (lambda (x) (Pair x x))))))

(assert (state? (:> (make-universal-type '(type) (lambda (x)   (Pair x x)))
                    (make-universal-type '(type type) (lambda (x y) (Pair x y))))))

(assert (not  (:> (make-universal-type '(type type) (lambda (x y) (Pair x y)))
                  (make-universal-type '(type) (lambda (x)   (Pair x x))))))

(let ([t (make-universal-type '(type) (lambda (x) x))])
  (assert (state? (:> Int t)))
  (assert (not (:> t Int)))
  (assert (state? (:> (Map t Int) (Map Float Int))))
  (assert (not (:> (Map Float Int) (Map t Int))))
  (assert (state? (:> (Map t Int) (Map Int t))))
  (assert (not (:> (Map Int t) (Map t Int))))
  (assert (state? (:> (make-function-type (vector (Map Int t) (Map Float t)) (Map t Int))
                      (make-function-type (vector (Map Int t) (Map Float t)) (Map t Int)))))
  (assert (state? (:> (make-function-type (vector (Map Char Int) (Map Int t) (Map Float t)) (Map t Int))
                      (make-function-type (vector (Map Char Int) (Map t Int) (Map t String)) (Map Float t))))))

(assert (state? (:> (make-function-type (vector (make-universal-type '(type) (lambda (x) (make-function-type (vector x) Float)))) Int)
                    (make-universal-type '(type) (lambda (x) (make-function-type (vector (make-function-type (vector x) Float)) Int))))))

(assert (state? (:> (make-function-type (vector (make-universal-type '(type) (lambda (x) (make-function-type (vector x String) Float)))) Int)
                    (make-universal-type '(type) (lambda (x) (make-function-type (vector (make-function-type (vector x x) Float)) Int))))))

(assert (state? (:> (make-function-type (vector (make-universal-type '(type) (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type '(type) (lambda (x) (make-function-type (vector (make-function-type (vector x String) Float)) Int))))))

(assert (state? (:> (make-function-type (vector (make-universal-type '(type) (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type '(type) (lambda (x) (make-function-type (vector (make-function-type (vector x x) Float)) Int))))))

(assert (state? (:> (make-function-type (vector (make-universal-type '(type) (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type '(type) (lambda (x) (make-function-type (vector (make-function-type (vector String x) Float)) Int))))))

(define gen:number
  (gen:one-of
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(define gen:size (gen:fixnum 0 20))

(define gen:text (gen:string 5))

(define gen:var-identifier-set0 (apply gen:elem-of (map (~~> (gensym "x")) (iota 20))))

(assert (state? (:> Real Real)))

(for-each
  (lambda (t)
    (assert (state? (:> Real t)))
    (assert (state? (:> t t)))
    (assert (not (:> t Real))))
  (list       Positive-Real  Negative-Real  Nonpositive-Real  Nonnegative-Real
        Float Positive-Float Negative-Float Nonpositive-Float Nonnegative-Float
        Int   Positive-Int   Negative-Int   Nonpositive-Int   Nonnegative-Int))

(define gen:negative-real (gen:one-of (gen:fixnum -10000 -1) (gen:flonum -10000.0 -0.0001)))
(define gen:positive-real (gen:one-of (gen:fixnum 1 10000) (gen:flonum 0.0001 10000.0)))
(define gen:nonnegative-real (gen:one-of (gen:fixnum 0 10000) (gen:flonum 0.0 10000.0)))
(define gen:nonpositive-real (gen:one-of (gen:fixnum -10000 0) (gen:flonum -10000.0 0.0)))

(define gen:exact-complex
  (let ([gen:r (gen:fixnum -10000 10000)]
        [gen:i (gen:one-of (gen:fixnum -10000 -1) (gen:fixnum 1 10000))])
    (lambda () (+ (force gen:r) (* (force gen:i) 0+i)))))

(define gen:inexact-complex
  (let ([gen:r (gen:flonum -10000.0 10000.0)]
        [gen:i (gen:one-of (gen:flonum -10000.0 -0.0001) (gen:flonum 0.0001 10000.0))])
    (lambda () (+ (force gen:r) (* (force gen:i) 0+i)))))

(define gen:positive-rational
  (gen:elem-of 2/3 2/5 2/7 2/9 5/3 5/2 5/7 5/9))

(define (gen:negative-rational) (* -1 (force gen:positive-rational)))

(define gen:rational-complex
  (let ([gen:r (gen:one-of gen:positive-rational gen:negative-rational)]
        [gen:i (gen:one-of gen:positive-rational gen:negative-rational)])
    (lambda () (+ (force gen:r) (* (force gen:i) 0+i)))))

(assert (state? (:> Complex Exact-Complex)))
(assert (state? (:> Complex Inexact-Complex)))

(assert (not (:> Exact-Complex Complex)))
(assert (not (:> Exact-Complex Inexact-Complex)))
(assert (not (:> Inexact-Complex Complex)))
(assert (not (:> Inexact-Complex Exact-Complex)))

(assert (state? (:> Complex Real)))
(assert (not (:> Real Complex)))

(assert (state? (:> Exact-Complex Int)))
(assert (not (:> Int Exact-Complex)))
(assert (not (:> Exact-Complex Float)))

(assert (state? (:> Inexact-Complex Float)))
(assert (not (:> Float Inexact-Complex)))
(assert (not (:> Inexact-Complex Int)))

(assert (not (:> Complex Rational-Complex)))
(assert (not (:> Rational-Complex Complex)))
(assert (state? (:> Rational-Complex Exact-Complex)))
(assert (not (:> Exact-Complex Rational-Complex)))

(assert (not (:> Positive-Rational 0)))
(assert (not (:> Negative-Rational 0)))
(assert (state? (:> Nonpositive-Rational 0)))
(assert (state? (:> Nonnegative-Rational 0)))

(assert (not (:> Positive-Rational 0)))
(assert (not (:> Negative-Rational 0)))
(assert (not (:> Nonpositive-Rational 0.0)))
(assert (not (:> Nonnegative-Rational 0.0)))

(assert (not (:> Positive-Real 0)))
(assert (not (:> Negative-Real 0)))
(assert (state? (:> Nonpositive-Real 0)))
(assert (state? (:> Nonnegative-Real 0)))

(assert (not (:> Positive-Real 0.0)))
(assert (not (:> Negative-Real 0.0)))
(assert (state? (:> Nonpositive-Real 0.0)))
(assert (state? (:> Nonnegative-Real 0.0)))

(assert (not (:> Positive-Int 0)))
(assert (not (:> Negative-Int 0)))
(assert (state? (:> Nonpositive-Int 0)))
(assert (state? (:> Nonnegative-Int 0)))

(assert (not (:> Positive-Int 0.0)))
(assert (not (:> Negative-Int 0.0)))
(assert (not (:> Nonpositive-Int 0.0)))
(assert (not (:> Nonnegative-Int 0.0)))

(assert (not (:> Positive-Float 0.0)))
(assert (not (:> Negative-Float 0.0)))
(assert (state? (:> Nonpositive-Float 0.0)))
(assert (state? (:> Nonnegative-Float 0.0)))

(assert (not (:> Positive-Float 0)))
(assert (not (:> Negative-Float 0)))
(assert (not (:> Nonpositive-Float 0)))
(assert (not (:> Nonnegative-Float 0)))

(do ([i 0 (add1 i)])
    ((>= i 1000))
  (assert (state? (:> Real (force gen:number))))
  (let ([negative-real (force gen:negative-real)])
    (assert (not (:> Nonnegative-Real negative-real)))
    (assert (state? (:> Negative-Real negative-real))))
  (let ([positive-real (force gen:positive-real)])
    (assert (not (:> Nonpositive-Real positive-real)))
    (assert (state? (:> Positive-Real positive-real))))
  (let ([nonnegative-real (force gen:nonnegative-real)])
    (assert (state? (:> Nonnegative-Real nonnegative-real)))
    (assert (not (:> Negative-Real nonnegative-real))))
  (let ([nonpositive-real (force gen:nonpositive-real)])
    (assert (state? (:> Nonpositive-Real nonpositive-real)))
    (assert (not (:> Positive-Real nonpositive-real))))
  (let ([exact-complex (force gen:exact-complex)])
    (assert (not (real? exact-complex)))
    (assert (state? (:> Complex exact-complex)))
    (assert (state? (:> Rational-Complex exact-complex)))
    (assert (state? (:> Exact-Complex exact-complex)))
    (assert (not (:> Inexact-Complex exact-complex)))
    (assert (not (:> Real exact-complex)))
    (assert (not (:> Int exact-complex))))
  (let ([rational-complex (force gen:rational-complex)])
    (assert (state? (:> Rational-Complex rational-complex)))
    (assert (not (:> Complex rational-complex)))
    (assert (not (:> Exact-Complex rational-complex)))
    (assert (not (:> Inexact-Complex rational-complex))))
  (let ([inexact-complex (force gen:inexact-complex)])
    (assert (not (real? inexact-complex)))
    (assert (state? (:> Complex inexact-complex)))
    (assert (not (:> Exact-Complex inexact-complex)))
    (assert (state? (:> Inexact-Complex inexact-complex)))
    (assert (not (:> Real inexact-complex)))
    (assert (not (:> Int inexact-complex))))
  (assert (state? (:> Rational (force (gen:fixnum -10000 10000)))))
  (let ([positive-exact (force (gen:fixnum 1 10000))])
    (assert (state? (:> Positive-Rational positive-exact)))
    (assert (state? (:> Nonnegative-Rational positive-exact)))
    (assert (not (:> Negative-Rational positive-exact)))
    (assert (not (:> Nonpositive-Rational positive-exact))))
  (let ([negative-exact (force (gen:fixnum -10000 -1))])
    (assert (not (:> Positive-Rational negative-exact)))
    (assert (not (:> Nonnegative-Rational negative-exact)))
    (assert (state? (:> Negative-Rational negative-exact)))
    (assert (state? (:> Nonpositive-Rational negative-exact))))
  (let ([positive-rational (force gen:positive-rational)])
    (assert (state? (:> Positive-Rational positive-rational)))
    (assert (state? (:> Nonnegative-Rational positive-rational)))
    (assert (not (:> Negative-Rational positive-rational)))
    (assert (not (:> Nonpositive-Rational positive-rational))))
  (let ([negative-rational (force gen:negative-rational)])
    (assert (not (:> Positive-Rational negative-rational)))
    (assert (not (:> Nonnegative-Rational negative-rational)))
    (assert (state? (:> Negative-Rational negative-rational)))
    (assert (state? (:> Nonpositive-Rational negative-rational)))))

(assert (state? (:> String String)))
(assert (state? (:> Char Char)))
(assert (state? (:> Bool Bool)))
(assert (state? (:> (FxVector) (FxVector))))
(assert (state? (:> (FlVector) (FlVector))))
(assert (state? (:> (ByteVector) (ByteVector))))

(assert (state? (:> (Vector Real) (Vector Int))))
(assert (state? (:> (Vector Real) (Vector Float))))
(assert (state? (:> (Vector Real) (Vector Real))))

(assert (not (:> (Vector Int) (Vector Real))))
(assert (not (:> (Vector Float) (Vector Real))))

(assert (state? (:> (Vector Real) (Vector 2 Int))))
(assert (state? (:> (Vector Real) (Vector 2 Float))))
(assert (state? (:> (Vector Real) (Vector 2 Real))))

(assert (state? (:> (Vector 2 Real) (Vector 2 Int))))
(assert (state? (:> (Vector 2 Real) (Vector 2 Float))))
(assert (state? (:> (Vector 2 Real) (Vector 2 Real))))

(assert (not (:> (Vector 2 Int) (Vector 2 Real))))
(assert (not (:> (Vector 2 Float) (Vector 2 Real))))

(assert (not (:> (Vector 3 Real) (Vector 2 Int))))
(assert (not (:> (Vector 3 Real) (Vector 2 Float))))
(assert (not (:> (Vector 3 Real) (Vector 2 Real))))

(assert (not (:> (Vector 3 Real) (Vector 4 Int))))
(assert (not (:> (Vector 3 Real) (Vector 4 Float))))
(assert (not (:> (Vector 3 Real) (Vector 4 Real))))

(assert (state? (:> (Vector 2 Real) `#(,Int ,Float))))
(assert (state? (:> `#(,Real ,Int) (Vector 2 Positive-Int))))
(assert (not (:> `#(,Real ,Int) (Vector 3 Positive-Int))))
(assert (not (:> `#(,Real ,Int) (Vector Positive-Int))))

(assert (not (:> (Vector 3 Real) `#(,Int ,Float))))
(assert (not (:> (Vector 2 Real) `#(,String ,Float))))

(assert (state? (:> `#(,Real ,Int) `#(,Real ,Int))))
(assert (state? (:> `#(,Real ,Int) `#(,Float ,Positive-Int))))
(assert (state? (:> `#(,Real ,Int) `#(,Int ,Positive-Int))))
(assert (not (:> `#(,Real ,Int) `#(,Real ,Int ,String))))
(assert (not (:> `#(,Real ,Int ,String) `#(,Real ,Int))))
(assert (not (:> `#(,Float ,Positive-Int) `#(,Real ,Int))))
(assert (not (:> `#(,Int ,Int) `#(,Real ,Int))))

(assert (state? (:> (Vector Real) `#(,Int ,Float))))
(assert (not (:> (Vector Real) `#(,Int ,String))))

(assert (state? (:> Bool #t)))
(assert (state? (:> Bool #f)))
(assert (not (:> #t Bool)))
(assert (not (:> #f Bool)))
(assert (state? (:> #t #t)))
(assert (state? (:> #f #f)))
(assert (not (:> #t #f)))
(assert (not (:> #f #t)))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:var-identifier-set0)]
          [t (force (gen:elem-of Real String Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
      (assert (not (:> Symbol t)))
      (assert (not (:> t Symbol)))
      (assert (not (:> x t)))
      (assert (not (:> t x)))
      (assert (not (:> x Symbol)))
      (assert (state? (:> x x)))
      (assert (state? (:> Symbol x))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:text)]
          [t (force (gen:elem-of Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
      (assert (not (:> String t)))
      (assert (not (:> t String)))
      (let ([t (force (gen:elem-of Symbol Real Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
        (assert (not (:> x t)))
        (assert (not (:> t x))))
      (assert (not (:> x String)))
      (assert (state? (:> x x)))
      (assert (state? (:> String x))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:char)]
          [t (force (gen:elem-of Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
      (assert (not (:> Char t)))
      (assert (not (:> t Char)))
      (let ([t (force (gen:elem-of Symbol Real String Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
        (assert (not (:> x t)))
        (assert (not (:> t x))))
      (assert (not (:> x Char)))
      (assert (state? (:> x x)))
      (assert (state? (:> Char x))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (list->fxvector (force (gen:list-of n (gen:fixnum -10000 10000))))]
          [x1 (list->fxvector (force (gen:list-of m (gen:fixnum -10000 10000))))]
          [t (force (gen:elem-of (FlVector) (FlVector n) (ByteVector) (ByteVector n)))]
          [sized-t (FxVector m)])
      (assert (not (:> t (FxVector))))
      (assert (not (:> (FxVector) t)))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
        (assert (not (:> x1 t)))
        (assert (not (:> t x1))))
      (assert (not (:> t sized-t)))
      (assert (not (:> sized-t t)))
      (assert (not (:> sized-t (FxVector))))
      (assert (not (:> sized-t (FxVector n))))
      (assert (state? (:> (FxVector) sized-t)))
      (assert (state? (:> sized-t sized-t)))
      (assert (not (:> sized-t x0)))
      (assert (state? (:> sized-t x1))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (list->flvector (force (gen:list-of n (gen:flonum -10000.0 10000.0))))]
          [x1 (list->flvector (force (gen:list-of m (gen:flonum -10000.0 10000.0))))]
          [t (force (gen:elem-of (ByteVector) (ByteVector n)))]
          [sized-t (FlVector m)])
      (assert (not (:> t (FlVector))))
      (assert (not (:> (FlVector) t)))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool (FxVector) (FxVector n) (ByteVector) (ByteVector n)))])
        (assert (not (:> x1 t)))
        (assert (not (:> t x1))))
      (assert (not (:> t sized-t)))
      (assert (not (:> sized-t t)))
      (assert (not (:> sized-t (FlVector))))
      (assert (not (:> sized-t (FlVector n))))
      (assert (state? (:> (FlVector) sized-t)))
      (assert (state? (:> sized-t sized-t)))
      (assert (not (:> sized-t x0)))
      (assert (state? (:> sized-t x1))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (u8-list->bytevector (force (gen:list-of n (gen:fixnum 0 #xFF))))]
          [x1 (u8-list->bytevector (force (gen:list-of m (gen:fixnum 0 #xFF))))]
          [sized-t (ByteVector m)])
      (assert (not (:> sized-t (ByteVector))))
      (assert (not (:> sized-t (ByteVector n))))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n)))])
        (assert (not (:> x1 t)))
        (assert (not (:> t x1))))
      (assert (state? (:> (ByteVector) sized-t)))
      (assert (state? (:> sized-t sized-t)))
      (assert (not (:> sized-t x0)))
      (assert (state? (:> sized-t x1))))))

(assert (state? (:> '() '())))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([t (force (gen:elem-of Symbol Real String Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
      (assert (not (:> '() t)))
      (assert (not (:> t '()))))))

(assert (state? (:> #!eof #!eof)))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([t (force (gen:elem-of Symbol Real String Char Bool (FxVector) (FxVector n) (FlVector) (FlVector n) (ByteVector) (ByteVector n)))])
      (assert (not (:> #!eof t)))
      (assert (not (:> t #!eof))))))

(assert (not (:> (make-union-type) 2)))

(assert (not (:> (make-union-type 1 "hello") 2)))

(assert (state? (:> (make-union-type 1 2 3) 2)))

(assert (not  (:> (make-union-type (ByteVector 3) (ByteVector 2))
                  #vu8())))

(assert (state? (:> (make-union-type (ByteVector 3) (ByteVector 1) (ByteVector 2))
                    #vu8(#x00))))

(assert (not  (:> (make-union-type (ByteVector 3) (ByteVector 1))
                  #vu8(#x00 #x00))))

(assert (state? (:> (make-union-type (ByteVector 0) (ByteVector))
                    #vu8(#x00 #x00 #x00))))

(assert (state? (:> (make-union-type 1 "hello")
                    (make-union-type 1 "hello"))))

(assert (not  (:> (make-union-type 1 "hello")
                  (make-union-type 1 "hello" 4))))

(assert (state? (:> (make-union-type 1 "hello" 4)
                    (make-union-type 1 "hello"))))

(assert (not (:> 4 (make-union-type 1 "hello" 4))))

(assert (state? (:> Real (make-union-type Real Int 5 4))))

(assert (not (:> Real (make-union-type Real Int 5 4 String))))

(assert (not (:> (make-refined-type Real '(cool #t)) Real)))

(assert (state? (:> Real (make-refined-type Real '(cool #t)))))

(assert (state? (:> (make-refined-type Real '(cool #t))
                    (make-refined-type Real '(cool #t)))))

(assert (not  (:> (make-refined-type Real '(cool #t) '(useful))
                  (make-refined-type Real '(cool #t)))))

(assert (state? (:> (make-refined-type Real '(cool #t))
                    (make-refined-type Real '(cool #t) '(useful)))))

(assert (not  (:> (make-refined-type Real '(cool #t))
                  (make-refined-type Real '(cool #f)))))

(assert (state? (:> (make-refined-type Real) Real)))
(assert (state? (:> Real (make-refined-type Real))))

(assert (state? (:> (make-refined-type Real)
                    (make-refined-type Real '(cool #t)))))

(assert (not  (:> (make-refined-type Real '(cool #t))
                  (make-refined-type Real))))

(assert (not  (:> (make-refined-type Real '(cool #f))
                  (make-refined-type String '(cool #f)))))

(assert (not (:> (make-refined-type String) Real)))
(assert (not (:> Real (make-refined-type String))))

(assert (not  (:> (make-refined-type String)
                  (make-refined-type Real '(cool #t)))))

(assert (not  (:> (make-refined-type Real `(nice ,String))
                  (make-refined-type Real '(nice "hello")))))

(define (Record r)
  (assert (row? r))
  (make-data-type '#:Record (vector r)))

(assert (equal? (format #f "~s" (make-type-row '([x . 5] [y . "hello"] [z . #f]) #f))
                "#<type-row {x: 5} {y: \"hello\"} {z: #f}>"))

(parameterize ([meta-types-counter 0])
  (assert (equal? (format #f "~s" (make-type-row '([x . 5] [y . "hello"]) (make-meta-row)))
                  "#<type-row {x: 5} {y: \"hello\"} | #:mr-0>"))
  (assert (equal? (format #f "~s" (make-type-row '([x . 5] [y . "hello"]) (make-skolem-row)))
                  "#<type-row {x: 5} {y: \"hello\"} | #:sr-1>")))

(assert (state? (:> (Record (make-type-row '() #f))
                    (make-universal-type '(row) (lambda (r) (Record r))))))

(assert (state? (:> (Record (make-type-row `([x . ,String] [y . ,Float]) #f))
                    (make-universal-type '(row) (lambda (r) (Record r))))))

(assert (state? (:> (Record (make-type-row `([x . ,String] [y . ,Float]) #f))
                    (Record (make-type-row `([x . ,String] [y . ,Float]) #f)))))

(assert (not  (:> (Record (make-type-row `([x . ,String] [y . ,Float]) #f))
                  (Record (make-type-row `([x . ,String] [y . ,Char]) #f)))))

(assert (not  (:> (Record (make-type-row `([x . ,String]) #f))
                  (Record (make-type-row `([x . ,String] [y . ,Char]) #f)))))

(assert (not  (:> (Record (make-type-row `([x . ,String] [y . ,Char]) #f))
                  (Record (make-type-row `([x . ,String]) #f)))))

(assert (not  (:> (Record (make-type-row `([x . ,String] [y . ,Char]) #f))
                  (Record (make-type-row `([x . ,String] [z . ,Int]) #f)))))

(assert (not  (:> (Record (make-type-row `([x . ,Float]) #f))
                  (Record (make-type-row `([x . ,String]) #f)))))

(assert (not  (:> (Record (make-type-row `([y . ,String]) #f))
                  (Record (make-type-row `([x . ,String]) #f)))))

(assert (state? (:> (Record (make-type-row `([x . ,Real]) #f))
                    (Record (make-type-row `([x . ,Int]) #f)))))

(assert (state? (:> (Record (make-type-row `([x . ,String] [y . ,Float]) #f))
                    (make-universal-type '(row) (lambda (r) (Record (make-type-row `([x . ,String] [y . ,Float]) r)))))))

(assert (state? (:> (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) #f))
                    (make-universal-type '(row) (lambda (r) (Record (make-type-row `([x . ,String]) r)))))))

(assert (state? (:> (make-universal-type '(row) (lambda (r) (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))))
                    (make-universal-type '(row) (lambda (r) (Record (make-type-row `([x . ,String]) r)))))))

(assert (state? (:> (make-universal-type '(row) (lambda (r)
                      (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                            (Record (make-type-row `([x . ,String] [z . ,Char]) r)))))
                    (make-universal-type '(row) (lambda (r)
                      (Pair (Record (make-type-row `([y . ,Float]) r))
                            (Record (make-type-row '() r))))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String] [z . ,Int]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record (make-type-row '() r))))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record (make-type-row '() r))))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record (make-type-row '() r))))))))

(assert (state? (:> (make-universal-type '(row) (lambda (r)
                      (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                            (Record (make-type-row `([x . ,String] [z . ,Char]) r)))))
                    (make-universal-type '(row) (lambda (r)
                      (Pair (Record (make-type-row `([y . ,Float]) r))
                            (Record r)))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String] [z . ,Int]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record r)))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record r)))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                          (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([y . ,Float]) r))
                          (Record r)))))))

(assert (state? (:> (make-universal-type '(row) (lambda (r)
                      (Pair (Record (make-type-row `([x . ,String] [z . ,Char]) r))
                            (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                    (make-universal-type '(row) (lambda (r)
                      (Pair (Record r)
                            (Record (make-type-row `([y . ,Float]) r))))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String] [z . ,Int]) r))
                          (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record r)
                          (Record (make-type-row `([y . ,Float]) r))))))))

(assert (not  (:> (make-universal-type '(row) (lambda (r)
                    (Pair (Record (make-type-row `([x . ,String]) r))
                          (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row) (lambda (r)
                    (Pair (Record r)
                          (Record (make-type-row `([y . ,Float]) r))))))))

(assert (not  (:> (make-universal-type '(row)
                    (lambda (r)
                      (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                            (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row)
                    (lambda (r)
                      (Pair (Record r)
                            (Record (make-type-row `([y . ,Float]) r))))))))

(assert (not  (:> (make-universal-type '(row)
                    (lambda (r)
                      (Pair (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r))
                            (Record (make-type-row `([x . ,String] [y . ,Float] [z . ,Char]) r)))))
                  (make-universal-type '(row)
                    (lambda (r)
                      (Pair (Record (make-type-row `([y . ,Float]) r))
                            (Record r)))))))

(assert (state? (:> (make-universal-type '(row)
                      (lambda (r) (Record (make-type-row `([x . ,String] [y . ,Float]) r))))
                    (make-universal-type '(row)
                      (lambda (r) (Record (make-type-row `([y . ,Float]) r)))))))

(assert (state? (:> (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Pair (Record (make-type-row '() r))
                                        (Record (make-type-row '() r))))
                          Int)))
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                            (vector (Pair (Record (make-type-row '() r))
                                          (Record (make-type-row '() r))))
                            Int))))))

(assert (not  (:> (make-universal-type '(row)
                    (lambda (r)
                      (make-function-type
                        (vector (Pair (Record (make-type-row '() r))
                                      (Record (make-type-row '() r))))
                        Int)))
                  (make-universal-type '(row)
                    (lambda (r)
                      (make-function-type
                          (vector (Pair (Record (make-type-row `([x . ,String]) r))
                                        (Record (make-type-row `([x . ,String]) r))))
                          Int))))))

(assert (state? (:> (make-function-type
                      (vector (make-universal-type '(row)
                                (lambda (r)
                                  (Record (make-type-row '() r)))))
                      Int)
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Record (make-type-row '() r)))
                          Int))))))

(assert (state? (:> (make-function-type
                      (vector (make-universal-type '(row)
                                (lambda (r)
                                  (Record (make-type-row `([x . ,Int] [y . ,Char]) r)))))
                      Int)
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Record (make-type-row `([y . ,Char] [z . ,String]) r)))
                          Int))))))

(assert (not  (:> (make-function-type
                    (vector (make-universal-type '(row)
                              (lambda (r)
                                (Record (make-type-row `([x . ,Int] [y . ,Char]) r)))))
                    Int)
                  (make-universal-type '(row)
                    (lambda (r)
                      (make-function-type
                        (vector (Record (make-type-row `([y . ,Float] [z . ,String]) r)))
                        Int))))))

(assert (not (:> (make-function-type
                    (vector (make-universal-type '(row)
                              (lambda (r)
                                (Pair (Record (make-type-row `([x . ,Int] [#(y) . ,Char]) r))
                                      (Record (make-type-row `() r))))))
                    Int)
                  (make-universal-type '(row)
                    (lambda (r)
                      (make-function-type
                        (vector (Pair (Record (make-type-row `([#(y) . ,Char] [z . ,String]) r))
                                      (Record (make-type-row `() r))))
                        Int))))))

(assert (state? (:> (make-function-type
                      (vector (make-universal-type '(row)
                                (lambda (r)
                                  (Pair (Record (make-type-row `([("abc" #vu8(#x00)) . ,Int] [y . ,Float]) r))
                                        (Record (make-type-row `([("abc" #vu8(#x00)) . ,Int]) r))))))
                      Int)
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Pair (Record (make-type-row `([y . ,Real] [z . ,String]) r))
                                        (Record (make-type-row `([z . ,String]) r))))
                          Int))))))

(define (FunkyRecord r)
  (assert (row? r))
  (make-data-type '#:FunkyRecords (vector r) (vector)))

(assert (state? (:> (make-function-type
                      (vector (make-universal-type '(row)
                                (lambda (r)
                                  (Pair (FunkyRecord (make-type-row `([(#t #t #!eof) . ,Int] [y . ,Real]) r))
                                        (FunkyRecord (make-type-row `([(#t #t #!eof) . ,Int]) r))))))
                      Int)
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Pair (FunkyRecord (make-type-row `([y . ,Float] [z . ,String]) r))
                                        (FunkyRecord (make-type-row `([z . ,String]) r))))
                          Int))))))

(assert (state? (:> (make-universal-type '(row)
                      (lambda (r)
                        (Pair (Record r)
                              (Record (make-type-row '() r)))))
                    (make-universal-type '(row)
                      (lambda (r)
                        (Pair (Record r)
                              (Record (make-type-row '() r))))))))

(assert (state? (:> (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (make-universal-type '(row)
                                    (lambda (r)
                                      (Pair (Record r)
                                            (Record r)))))
                          Int)))
                    (make-universal-type '(row)
                      (lambda (r)
                        (make-function-type
                          (vector (Pair (Record r)
                                        (Record r)))
                          Int))))))

(assert (not  (:> (make-universal-type '(row)
                    (lambda (r) (Record (make-type-row '() r))))
                  (Record (make-type-row '() #f)))))

(assert (not  (:> (make-universal-type '(row)
                    (lambda (r)
                      (make-function-type
                        (vector (Record (make-type-row '() r)))
                        Int)))
                  (make-function-type
                    (vector (Record (make-type-row '() #f)))
                    Int))))

(assert (not  (:> (make-universal-type '(row row)
                    (lambda (r s)
                      (Pair (Record r) (Record s))))
                  (make-universal-type '(row)
                    (lambda (t)
                      (Pair (Record t) (Record t)))))))

(assert (not  (:> (make-universal-type '(row row)
                    (lambda (r s)
                      (Pair (Record (make-type-row '() r))
                            (Record (make-type-row '() s)))))
                  (make-universal-type '(row)
                    (lambda (r)
                      (Pair (Record (make-type-row '() r))
                            (Record (make-type-row '() r))))))))

(define InfiniteList-id '#:InfiniteList)
(define (InfiniteList t)
  (assert (type? t))
  (make-mu-type
    (make-data-type InfiniteList-id (vector t))
    (delay (Pair t (InfiniteList t)))))

(assert (state? (:> (InfiniteList Int) (InfiniteList Positive-Int))))
(assert (not (:> (InfiniteList Positive-Int) (InfiniteList Int))))

(assert (state? (:> (InfiniteList Real) (Pair Positive-Int (InfiniteList Float)))))
(assert (state? (:> (Pair Real (InfiniteList Int)) (InfiniteList Positive-Int))))

(define List-id '#:List)
(define (List t)
  (assert (type? t))
  (make-mu-type
    (make-data-type List-id (vector t))
    (delay (make-union-type (Pair t (List t)) '()))))

(assert (state? (:> (List Int) (List Positive-Int))))
(assert (not (:> (List Positive-Int) (List Int))))

(assert (state? (:> (List Real) (Pair Positive-Int (List Float)))))
(assert (not (:> (Pair Real (List Int)) (List Positive-Int))))

(assert (state? (:> Any Int)))
(assert (state? (:> Any Float)))
(assert (state? (:> Any String)))
(assert (state? (:> Any Char)))
(assert (state? (:> Any Any)))

(assert (not (:> Int Any)))
(assert (not (:> Float Any)))
(assert (not (:> String Any)))
(assert (not (:> Char Any)))

(let ([x (make-meta-type)])
  (assert (not  (~> (:> x (make-function-type (vector) Int))
                    (:> x (make-function-type (vector) Real) <>)))))
