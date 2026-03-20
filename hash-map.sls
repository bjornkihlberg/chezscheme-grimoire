#!chezscheme

(library (hash-map)
  (export (rename [make-hash-map hash-map])
          hash-map?
          hash-map-size
          hash-map-insert
          hash-map-delete
          hash-map-lookup
          hash-map-empty?
          hash-map-empty)

  (import (chezscheme)
          (dbg))

  (define-record-type hash-map
    [fields size content]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 #f)]
                  [(leaf)
                    (meta-cond [(zero? (optimize-level))
                                  (assert (vector? leaf))
                                  (assert (= (vector-length leaf) 3))
                                  (assert (fixnum? (vector-ref leaf 0)))])
                    (new 1 leaf)]
                  [(left right)
                    (meta-cond [(zero? (optimize-level))
                                  (assert (hash-map? left))
                                  (assert (hash-map? right))])
                    (new
                      (fx+ (hash-map-size left) (hash-map-size right))
                      (cons left right))]))])

  (define hash-map-empty (make-hash-map))

  (define (hash-map-empty? hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm))])
    (not (hash-map-content hm)))

  (define (hash-map-singleton? hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-singleton? "expected (hash-map? hm) but got ~s" hm))])
    (vector? (hash-map-content hm)))

  (define (hash-map-insert k v hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-insert "expected (hash-map? hm) but got ~s" hm))])
    todo)

  (define (hash-map-delete k hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-delete "expected (hash-map? hm) but got ~s" hm))])
    todo)

  (define (hash-map-lookup k hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-lookup "expected (hash-map? hm) but got ~s" hm))])
    todo))
