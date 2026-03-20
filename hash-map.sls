#!chezscheme

(library (hash-map)
  (export hash-map?
          hash-map-size
          hash-map-empty)

  (import (chezscheme))

  (define-record-type (hash-map unsafe-make-hash-map hash-map?)
    [fields size array])

  (define hash-map-empty (unsafe-make-hash-map 0 #f)))
