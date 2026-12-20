#!chezscheme

(import (chezscheme)
        (static-analysis type-checker simple)
        (only (utilities) ~>))

(define Int (make-data-type '#:Int))
(define Float (make-data-type '#:Float))
(define String (make-data-type '#:String))
(define Char (make-data-type '#:Char))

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
