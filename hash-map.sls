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

  (define (hash-map-empty) (unsafe-make-hash-map #f))

  (define (hash-map-empty? hm)
    (if (hash-map? hm)
        (not (hash-map-array hm))
        (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm)))

  (define (hash-map-insert k v hm)
    (unless (hash-map? hm) (assertion-violationf 'hash-map-insert "expected (hash-map? hm) but got ~s" hm))
    (unsafe-make-hash-map
      (let loop ([depth 0] [hash/k/v (cons* (equal-hash k) k v)] [hm (hash-map-array hm)])
        (when (fxpositive? depth) (assert (not (fxzero? (fxarithmetic-shift-right (car hash/k/v) (fx1- depth))))))
        (let ([ix (fxand #b11 (fxarithmetic-shift-right (car hash/k/v) depth))])
          (if hm
              (let ([item (vector-ref hm ix)])
                  (cond [(vector? item) (vector-set/copy hm ix (loop (fx1+ depth) hash/k/v item))]
                        [(pair? item)
                          (if (fx= (car hash/k/v) (car item))
                              (vector-set/copy hm ix hash/k/v)
                              (vector-set/copy hm ix
                                (loop (fx1+ depth) hash/k/v
                                      (loop (fx1+ depth) item #f))))]
                        [else (vector-set/copy hm ix hash/k/v)]))
              (let ([result (make-vector 4)])
                (vector-set! result ix hash/k/v)
                result))))))

  (define (hash-map-lookup k hm)
    (unless (hash-map? hm) (assertion-violationf 'hash-map-lookup "expected (hash-map? hm) but got ~s" hm))
    (let ([hash (equal-hash k)])
      (let loop ([ix-hash hash] [hm (hash-map-array hm)])
        (and hm
          (let ([cell (vector-ref hm (fxand #b11 ix-hash))])
            (cond [(pair? cell) (and (fx= hash (car cell)) (cdr cell))]
                  [(vector? cell) (loop (fxarithmetic-shift-right ix-hash 1) cell)]
                  [else #f])))))))
