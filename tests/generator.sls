#!chezscheme

(library (tests generator)
  (export gen:char
          gen:string
          gen:fixnum
          gen:flonum
          gen:one-of
          gen:elem-of
          gen:list-of
          gen:list-of-unique)

  (import (chezscheme))

  (define gen:char
    (lambda () (integer->char (random #xFF))))

  (define (gen:string n)
    (lambda ()
      (let ([s (make-string n)])
        (do ([i 0 (fx1+ i)])
            ((fx>= i n) s)
          (string-set! s i (gen:char))))))

  (define (gen:fixnum lower upper)
    (lambda () (fx+ (random (fx- upper lower)) lower)))

  (define (gen:flonum lower upper)
    (lambda () (fl+ (fl* (random 1.0) (fl- upper lower)) lower)))

  (define (gen:one-of gen0 gen1 . gens)
    (let ([gens (apply vector gen0 gen1 gens)])
      (lambda () ((vector-ref gens (random (vector-length gens)))))))

  (define (gen:elem-of . items)
    (let ([items (apply vector items)])
      (lambda () (vector-ref items (random (vector-length items))))))

  (define (gen:list-of n gen)
    (lambda ()
      (let loop ([acc '()] [n n])
        (if (positive? n)
            (loop (cons (gen) acc) (sub1 n))
            acc))))

  (define (gen:list-of-unique n gen)
    (lambda ()
      (let loop ([acc '()] [n n])
        (if (positive? n)
            (let ([item (gen)])
              (if (member item acc)
                  (loop acc n)
                  (loop (cons item acc) (sub1 n))))
            acc)))))
