#!chezscheme

(import (chezscheme)
        (hash-map))

(assert (hash-map? hash-map-empty))
(assert (zero? (hash-map-size hash-map-empty)))
