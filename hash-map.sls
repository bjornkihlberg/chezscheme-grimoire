#!chezscheme

(library (hash-map)
  (export hash-map?
          hash-map-empty?
          hash-map-empty)

  (import (chezscheme)
          (dbg))

  (define (lcg x) (fxmod (fx+ (fx* 1664525 x) 1013904223) 4294967296))

  (define-record-type (hash-map unsafe-make-hash-map hash-map?)
    [fields array])

  (define hash-map-empty (unsafe-make-hash-map #f))

  (define (hash-map-empty? hm)
    (if (hash-map? hm)
        (not (hash-map-array hm))
        (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm))))
