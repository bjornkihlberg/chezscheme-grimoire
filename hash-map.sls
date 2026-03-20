#!chezscheme

(library (hash-map)
  (export hash-map?
          hash-map-insert
          hash-map-lookup
          hash-map-empty?
          hash-map-empty)

  (import (chezscheme)
          (dbg))

  (define (lcg x) (mod (* 48271 x) 2147483647))

  (define-record-type (hash-map unsafe-make-hash-map hash-map?)
    [fields array])

  (define hash-map-empty (unsafe-make-hash-map #f))

  (define (hash-map-empty? hm)
    (if (hash-map? hm)
        (not (hash-map-array hm))
        (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm)))

  (define (hash-map-insert k v hm)
    (unsafe-make-hash-map
      (if (hash-map-array hm)
          todo
          (let ([result (make-vector 8 #f)])
            (vector-set! result (fxmod (lcg (equal-hash k)) 8) (cons k v))
            result))))

  (define (hash-map-lookup k hm)
    (let ([hm (hash-map-array hm)] [hash (lcg (equal-hash k))])
      (and hm
        (let ([cell (vector-ref hm (fxmod hash 8))])
          (cond [(pair? cell) (and (= hash (lcg (equal-hash (car cell)))) cell)]
                [(vector? cell) todo]
                [else #f]))))))
