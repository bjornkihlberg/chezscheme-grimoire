#!chezscheme

(library (tests generator)
  (export gen:char
          gen:string
          gen:fixnum
          gen:flonum
          gen:boolean
          gen:one-of
          gen:elem-of
          gen:list-of
          gen:list-of-unique
          gen:shuffle)

  (import (chezscheme)
          (utilities))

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
    (let ([gens (list->vector (filter (lambda (x) x) (cons* gen0 gen1 gens)))])
      (assert (fx>= (vector-length gens) 2))
      (lambda () ((vector-ref gens (random (vector-length gens)))))))

  (define (gen:elem-of item . items)
    (let ([items (apply vector item items)])
      (lambda () (vector-ref items (random (vector-length items))))))

  (define gen:boolean (gen:elem-of #t #f))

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
            acc))))
  
  (define (gen:shuffle item . items)
    (let ([items (apply vector item items)])
      (lambda ()
        (let loop ([acc '()] [mask (sub1 (bitwise-arithmetic-shift-left #b1 (vector-length items)))])
          (let ([n (bitwise-bit-count mask)])
            (if (zero? n)
                acc
                (let ([i (assert (bitwise-nth-bit mask (random n)))] )
                  (loop (cons (vector-ref items i) acc)
                        (bitwise-xor mask (bitwise-arithmetic-shift-left 1 i)))))))))))
