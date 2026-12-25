#!chezscheme

(import (chezscheme)
        (static-analysis type-checker simple)
        (tests generator)
        (only (utilities) ~> ~~>))

(random-seed 1234567)

(assert (state? (:> Int Int initial-state)))
(assert (state? (:> Float Float initial-state)))
(assert (not (:> Int Float initial-state)))
(assert (not (:> Float Int initial-state)))

(define (List items) (make-data-type '#:List (vector items)))

(assert (state? (:> (List Int) (List Int) initial-state)))
(assert (not (:> (List Int) (List Float) initial-state)))

(define (Map keys items) (make-data-type '#:List (vector keys) (vector items)))

(assert (state? (:> (Map Int String) (Map Int String) initial-state)))
(assert (not (:> (Map Int String) (Map Int Float) initial-state)))
(assert (not (:> (Map Char String) (Map Int String) initial-state)))

(assert (state? (:> (make-universal-type (lambda (x) x)) (make-universal-type (lambda (x) x)) initial-state)))
(assert (state? (:> Int (make-universal-type (lambda (x) x)) initial-state)))
(assert (not (:> (make-universal-type (lambda (x) x)) Int initial-state)))

(define (Pair a b) (make-data-type '#:Pair (vector a b)))

(assert (state? (:> (Pair Int Int)
                    (make-universal-type (lambda (x) (Pair x x)))
                    initial-state)))

(assert (state? (:> (Pair Int Int)
                    (make-universal-type (lambda (x y) (Pair x y)))
                    initial-state)))

(assert (state? (:> (Pair Int Float)
                    (make-universal-type (lambda (x y) (Pair x y)))
                    initial-state)))

(assert (not  (:> (Pair Int Float)
                  (make-universal-type (lambda (x) (Pair x x)))
                  initial-state)))

(assert (state? (:> (Map (Pair Int Int) Float)
                    (make-universal-type (lambda (x) (Map (Pair x x) Float)))
                    initial-state)))

(assert (state? (:> (make-universal-type (lambda (x) (Pair x x)))
                    (make-universal-type (lambda (x) (Pair x x)))
                    initial-state)))

(assert (state? (:> (make-universal-type (lambda (x)   (Pair x x)))
                    (make-universal-type (lambda (x y) (Pair x y)))
                    initial-state)))

(assert (not  (:> (make-universal-type (lambda (x y) (Pair x y)))
                  (make-universal-type (lambda (x)   (Pair x x)))
                  initial-state)))

(let ([t (make-universal-type (lambda (x) x))])
  (assert (state? (:> Int t initial-state)))
  (assert (not (:> t Int initial-state)))
  (assert (state? (:> (Map t Int) (Map Float Int) initial-state)))
  (assert (not (:> (Map Float Int) (Map t Int) initial-state)))
  (assert (state? (:> (Map t Int) (Map Int t) initial-state)))
  (assert (not (:> (Map Int t) (Map t Int) initial-state)))
  (assert (state? (:> (make-function-type (vector (Map Int t) (Map Float t)) (Map t Int))
                      (make-function-type (vector (Map Int t) (Map Float t)) (Map t Int))
                      initial-state)))
  (assert (state? (:> (make-function-type (vector (Map Char Int) (Map Int t) (Map Float t)) (Map t Int))
                      (make-function-type (vector (Map Char Int) (Map t Int) (Map t String)) (Map Float t))
                      initial-state))))

(assert (state? (:> (make-function-type (vector (make-universal-type (lambda (x) (make-function-type (vector x) Float)))) Int)
                    (make-universal-type (lambda (x) (make-function-type (vector (make-function-type (vector x) Float)) Int)))
                    initial-state)))

(assert (state? (:> (make-function-type (vector (make-universal-type (lambda (x) (make-function-type (vector x String) Float)))) Int)
                    (make-universal-type (lambda (x) (make-function-type (vector (make-function-type (vector x x) Float)) Int)))
                    initial-state)))

(assert (state? (:> (make-function-type (vector (make-universal-type (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type (lambda (x) (make-function-type (vector (make-function-type (vector x String) Float)) Int)))
                    initial-state)))

(assert (state? (:> (make-function-type (vector (make-universal-type (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type (lambda (x) (make-function-type (vector (make-function-type (vector x x) Float)) Int)))
                    initial-state)))

(assert (state? (:> (make-function-type (vector (make-universal-type (lambda (x) (make-function-type (vector x x) Float)))) Int)
                    (make-universal-type (lambda (x) (make-function-type (vector (make-function-type (vector String x) Float)) Int)))
                    initial-state)))

(define gen:number
  (gen:one-of
    (gen:fixnum -1000 1000)
    (gen:flonum -1000.0 1000.0)))

(define gen:size (gen:fixnum 0 20))

(define gen:text (gen:string 5))

(define gen:var-identifier-set0 (apply gen:elem-of (map (~~> (gensym "x")) (iota 20))))

(assert (state? (:> Real Real initial-state)))

(for-each
  (lambda (t)
    (assert (state? (:> Real t initial-state)))
    (assert (state? (:> t t initial-state)))
    (assert (not (:> t Real initial-state))))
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

(assert (state? (:> Complex Exact-Complex initial-state)))
(assert (state? (:> Complex Inexact-Complex initial-state)))

(assert (not (:> Exact-Complex Complex initial-state)))
(assert (not (:> Exact-Complex Inexact-Complex initial-state)))
(assert (not (:> Inexact-Complex Complex initial-state)))
(assert (not (:> Inexact-Complex Exact-Complex initial-state)))

(assert (state? (:> Complex Real initial-state)))
(assert (not (:> Real Complex initial-state)))

(assert (state? (:> Exact-Complex Int initial-state)))
(assert (not (:> Int Exact-Complex initial-state)))
(assert (not (:> Exact-Complex Float initial-state)))

(assert (state? (:> Inexact-Complex Float initial-state)))
(assert (not (:> Float Inexact-Complex initial-state)))
(assert (not (:> Inexact-Complex Int initial-state)))
'
(assert (not (:> Complex Rational-Complex initial-state)))
(assert (not (:> Rational-Complex Complex initial-state)))
(assert (state? (:> Rational-Complex Exact-Complex initial-state)))
(assert (not (:> Exact-Complex Rational-Complex initial-state)))

(assert (not (:> Positive-Rational 0 initial-state)))
(assert (not (:> Negative-Rational 0 initial-state)))
(assert (state? (:> Nonpositive-Rational 0 initial-state)))
(assert (state? (:> Nonnegative-Rational 0 initial-state)))

(assert (not (:> Positive-Rational 0 initial-state)))
(assert (not (:> Negative-Rational 0 initial-state)))
(assert (not (:> Nonpositive-Rational 0.0 initial-state)))
(assert (not (:> Nonnegative-Rational 0.0 initial-state)))

(assert (not (:> Positive-Real 0 initial-state)))
(assert (not (:> Negative-Real 0 initial-state)))
(assert (state? (:> Nonpositive-Real 0 initial-state)))
(assert (state? (:> Nonnegative-Real 0 initial-state)))

(assert (not (:> Positive-Real 0.0 initial-state)))
(assert (not (:> Negative-Real 0.0 initial-state)))
(assert (state? (:> Nonpositive-Real 0.0 initial-state)))
(assert (state? (:> Nonnegative-Real 0.0 initial-state)))

(assert (not (:> Positive-Int 0 initial-state)))
(assert (not (:> Negative-Int 0 initial-state)))
(assert (state? (:> Nonpositive-Int 0 initial-state)))
(assert (state? (:> Nonnegative-Int 0 initial-state)))

(assert (not (:> Positive-Int 0.0 initial-state)))
(assert (not (:> Negative-Int 0.0 initial-state)))
(assert (not (:> Nonpositive-Int 0.0 initial-state)))
(assert (not (:> Nonnegative-Int 0.0 initial-state)))

(assert (not (:> Positive-Float 0.0 initial-state)))
(assert (not (:> Negative-Float 0.0 initial-state)))
(assert (state? (:> Nonpositive-Float 0.0 initial-state)))
(assert (state? (:> Nonnegative-Float 0.0 initial-state)))

(assert (not (:> Positive-Float 0 initial-state)))
(assert (not (:> Negative-Float 0 initial-state)))
(assert (not (:> Nonpositive-Float 0 initial-state)))
(assert (not (:> Nonnegative-Float 0 initial-state)))

(do ([i 0 (add1 i)])
    ((>= i 1000))
  (assert (state? (:> Real (force gen:number) initial-state)))
  (let ([negative-real (force gen:negative-real)])
    (assert (not (:> Nonnegative-Real negative-real initial-state)))
    (assert (state? (:> Negative-Real negative-real initial-state))))
  (let ([positive-real (force gen:positive-real)])
    (assert (not (:> Nonpositive-Real positive-real initial-state)))
    (assert (state? (:> Positive-Real positive-real initial-state))))
  (let ([nonnegative-real (force gen:nonnegative-real)])
    (assert (state? (:> Nonnegative-Real nonnegative-real initial-state)))
    (assert (not (:> Negative-Real nonnegative-real initial-state))))
  (let ([nonpositive-real (force gen:nonpositive-real)])
    (assert (state? (:> Nonpositive-Real nonpositive-real initial-state)))
    (assert (not (:> Positive-Real nonpositive-real initial-state))))
  (let ([exact-complex (force gen:exact-complex)])
    (assert (not (real? exact-complex)))
    (assert (state? (:> Complex exact-complex initial-state)))
    (assert (state? (:> Rational-Complex exact-complex initial-state)))
    (assert (state? (:> Exact-Complex exact-complex initial-state)))
    (assert (not (:> Inexact-Complex exact-complex initial-state)))
    (assert (not (:> Real exact-complex initial-state)))
    (assert (not (:> Int exact-complex initial-state))))
  (let ([rational-complex (force gen:rational-complex)])
    (assert (state? (:> Rational-Complex rational-complex initial-state)))
    (assert (not (:> Complex rational-complex initial-state)))
    (assert (not (:> Exact-Complex rational-complex initial-state)))
    (assert (not (:> Inexact-Complex rational-complex initial-state))))
  (let ([inexact-complex (force gen:inexact-complex)])
    (assert (not (real? inexact-complex)))
    (assert (state? (:> Complex inexact-complex initial-state)))
    (assert (not (:> Exact-Complex inexact-complex initial-state)))
    (assert (state? (:> Inexact-Complex inexact-complex initial-state)))
    (assert (not (:> Real inexact-complex initial-state)))
    (assert (not (:> Int inexact-complex initial-state))))
  (assert (state? (:> Rational (force (gen:fixnum -10000 10000)) initial-state)))
  (let ([positive-exact (force (gen:fixnum 1 10000))])
    (assert (state? (:> Positive-Rational positive-exact initial-state)))
    (assert (state? (:> Nonnegative-Rational positive-exact initial-state)))
    (assert (not (:> Negative-Rational positive-exact initial-state)))
    (assert (not (:> Nonpositive-Rational positive-exact initial-state))))
  (let ([negative-exact (force (gen:fixnum -10000 -1))])
    (assert (not (:> Positive-Rational negative-exact initial-state)))
    (assert (not (:> Nonnegative-Rational negative-exact initial-state)))
    (assert (state? (:> Negative-Rational negative-exact initial-state)))
    (assert (state? (:> Nonpositive-Rational negative-exact initial-state))))
  (let ([positive-rational (force gen:positive-rational)])
    (assert (state? (:> Positive-Rational positive-rational initial-state)))
    (assert (state? (:> Nonnegative-Rational positive-rational initial-state)))
    (assert (not (:> Negative-Rational positive-rational initial-state)))
    (assert (not (:> Nonpositive-Rational positive-rational initial-state))))
  (let ([negative-rational (force gen:negative-rational)])
    (assert (not (:> Positive-Rational negative-rational initial-state)))
    (assert (not (:> Nonnegative-Rational negative-rational initial-state)))
    (assert (state? (:> Negative-Rational negative-rational initial-state)))
    (assert (state? (:> Nonpositive-Rational negative-rational initial-state)))))

(assert (state? (:> String String initial-state)))
(assert (state? (:> Char Char initial-state)))
(assert (state? (:> Bool Bool initial-state)))
(assert (state? (:> FxVector FxVector initial-state)))
(assert (state? (:> FlVector FlVector initial-state)))
(assert (state? (:> ByteVector ByteVector initial-state)))

(assert (state? (:> Bool #t initial-state)))
(assert (state? (:> Bool #f initial-state)))
(assert (not (:> #t Bool initial-state)))
(assert (not (:> #f Bool initial-state)))
(assert (state? (:> #t #t initial-state)))
(assert (state? (:> #f #f initial-state)))
(assert (not (:> #t #f initial-state)))
(assert (not (:> #f #t initial-state)))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:var-identifier-set0)]
          [t (force (gen:elem-of Real String Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
      (assert (not (:> Symbol t initial-state)))
      (assert (not (:> t Symbol initial-state)))
      (assert (not (:> x t initial-state)))
      (assert (not (:> t x initial-state)))
      (assert (not (:> x Symbol initial-state)))
      (assert (state? (:> x x initial-state)))
      (assert (state? (:> Symbol x initial-state))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:text)]
          [t (force (gen:elem-of Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
      (assert (not (:> String t initial-state)))
      (assert (not (:> t String initial-state)))
      (let ([t (force (gen:elem-of Symbol Real Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
        (assert (not (:> x t initial-state)))
        (assert (not (:> t x initial-state))))
      (assert (not (:> x String initial-state)))
      (assert (state? (:> x x initial-state)))
      (assert (state? (:> String x initial-state))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([x (force gen:char)]
          [t (force (gen:elem-of Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
      (assert (not (:> Char t initial-state)))
      (assert (not (:> t Char initial-state)))
      (let ([t (force (gen:elem-of Symbol Real String Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
        (assert (not (:> x t initial-state)))
        (assert (not (:> t x initial-state))))
      (assert (not (:> x Char initial-state)))
      (assert (state? (:> x x initial-state)))
      (assert (state? (:> Char x initial-state))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (list->fxvector (force (gen:list-of n (gen:fixnum -10000 10000))))]
          [x1 (list->fxvector (force (gen:list-of m (gen:fixnum -10000 10000))))]
          [t (force (gen:elem-of FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))]
          [sized-t (SizedFxVector m)])
      (assert (not (:> t FxVector initial-state)))
      (assert (not (:> FxVector t initial-state)))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
        (assert (not (:> x1 t initial-state)))
        (assert (not (:> t x1 initial-state))))
      (assert (not (:> t sized-t initial-state)))
      (assert (not (:> sized-t t initial-state)))
      (assert (not (:> sized-t FxVector initial-state)))
      (assert (not (:> sized-t (SizedFxVector n) initial-state)))
      (assert (state? (:> FxVector sized-t initial-state)))
      (assert (state? (:> sized-t sized-t initial-state)))
      (assert (not (:> sized-t x0 initial-state)))
      (assert (state? (:> sized-t x1 initial-state))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (list->flvector (force (gen:list-of n (gen:flonum -10000.0 10000.0))))]
          [x1 (list->flvector (force (gen:list-of m (gen:flonum -10000.0 10000.0))))]
          [t (force (gen:elem-of ByteVector (SizedByteVector n)))]
          [sized-t (SizedFlVector m)])
      (assert (not (:> t FlVector initial-state)))
      (assert (not (:> FlVector t initial-state)))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool FxVector (SizedFxVector n) ByteVector (SizedByteVector n)))])
        (assert (not (:> x1 t initial-state)))
        (assert (not (:> t x1 initial-state))))
      (assert (not (:> t sized-t initial-state)))
      (assert (not (:> sized-t t initial-state)))
      (assert (not (:> sized-t FlVector initial-state)))
      (assert (not (:> sized-t (SizedFlVector n) initial-state)))
      (assert (state? (:> FlVector sized-t initial-state)))
      (assert (state? (:> sized-t sized-t initial-state)))
      (assert (not (:> sized-t x0 initial-state)))
      (assert (state? (:> sized-t x1 initial-state))))))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let* ([n (force gen:size)] [m (+ (force gen:size) n 1)])
    (assert (not (fx= n m)))
    (let ([x0 (u8-list->bytevector (force (gen:list-of n (gen:fixnum 0 #xFF))))]
          [x1 (u8-list->bytevector (force (gen:list-of m (gen:fixnum 0 #xFF))))]
          [sized-t (SizedByteVector m)])
      (assert (not (:> sized-t ByteVector initial-state)))
      (assert (not (:> sized-t (SizedByteVector n) initial-state)))
      (let ([t (force (gen:elem-of Symbol Real String Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n)))])
        (assert (not (:> x1 t initial-state)))
        (assert (not (:> t x1 initial-state))))
      (assert (state? (:> ByteVector sized-t initial-state)))
      (assert (state? (:> sized-t sized-t initial-state)))
      (assert (not (:> sized-t x0 initial-state)))
      (assert (state? (:> sized-t x1 initial-state))))))

(assert (state? (:> '() '() initial-state)))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([t (force (gen:elem-of Symbol Real String Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
      (assert (not (:> '() t initial-state)))
      (assert (not (:> t '() initial-state))))))

(assert (state? (:> #!eof #!eof initial-state)))

(do ([i 0 (add1 i)])
    ((>= i 100))
  (let ([n (force gen:size)])
    (let ([t (force (gen:elem-of Symbol Real String Char Bool FxVector (SizedFxVector n) FlVector (SizedFlVector n) ByteVector (SizedByteVector n)))])
      (assert (not (:> #!eof t initial-state)))
      (assert (not (:> t #!eof initial-state))))))


