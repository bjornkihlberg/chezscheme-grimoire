#!chezscheme

(library (hash-map)
  (export hash-map?
          hash-map-insert
          hash-map-lookup
          hash-map-empty?
          hash-map-empty)

  (import (chezscheme)
          (dbg))

  (define-record-type (hash-map unsafe-make-hash-map hash-map?)
    [fields array])

  (define hash-map-empty (unsafe-make-hash-map #f))

  (define (hash-map-empty? hm)
    (if (hash-map? hm)
        (not (hash-map-array hm))
        (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm)))

  (define (hash-map-insert k v hm)
    (unsafe-make-hash-map
      (let loop ([depth 0] [hash (equal-hash k)] [k/v (cons k v)] [hm (hash-map-array hm)])
        (when (positive? depth) (assert (not (zero? (bitwise-arithmetic-shift-right hash (sub1 depth))))))
        (let ([ix (bitwise-and #b11 (bitwise-arithmetic-shift-right hash depth))])
          (if hm
              (let ([item (vector-ref hm ix)])
                  (cond [(pair? item)
                          (let ([item-hash (equal-hash (car item))])
                            (if (= hash item-hash)
                                (vector-set/copy hm ix k/v)
                                (vector-set/copy hm ix
                                  (loop (add1 depth) hash k/v
                                        (loop (add1 depth) item-hash item #f)))))]
                        [(vector? item) (vector-set/copy hm ix (loop (add1 depth) hash k/v item))]
                        [else (vector-set/copy hm ix k/v)]))
              (let ([result (make-vector 4 #f)])
                (vector-set! result ix k/v)
                result))))))

  (define (hash-map-lookup k hm)
    (let ([hash (equal-hash k)])
      (let loop ([depth 0] [hm (hash-map-array hm)])
        (and hm
          (let ([ix (bitwise-and #b11 (bitwise-arithmetic-shift-right hash depth))])
            (let ([cell (vector-ref hm ix)])
              (cond [(pair? cell) (and (= hash (equal-hash (car cell))) cell)]
                    [(vector? cell) (loop (add1 depth) cell)]
                    [else #f]))))))))
