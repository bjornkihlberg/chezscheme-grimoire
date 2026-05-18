#!chezscheme

(library (unification types)
  (export default-type-unifier
          default-type-predicate
          opaque-type?
          opaque-type-label
          make-rtd-type
          union-of
          truthy-type
          pair-type
          symbol-type
          char-type
          positive-float-type
          negative-float-type
          positive-integer-type
          negative-integer-type
          vector-type?
          vector-type-label
          vector-type-size
          generic-vector-type
          string-type
          bytevector-type
          fxvector-type
          flvector-type
          make-hash-set-type
          hash-set-type?
          make-hash-map-type
          hash-map-type?
          make-union-type
          union-type?)

  (import (chezscheme)
          (only (unification core) type type?)
          (hash-map)
          (hash-set)
          (only (utilities) ~>)
          (dbg))

  (module (make-truthy-type truthy-type?)
    (define-record-type truthy-type
      [parent type]
      [protocol (lambda (new)
                  (lambda ()
                    (force method-initialization)
                    ((new))))])

    (define method-initialization
      (delay (begin (record-type-hash-procedure (record-type-descriptor truthy-type)
                      (lambda (#:r #:hash) (symbol-hash '#:truthy-type)))

                    (record-writer (record-type-descriptor truthy-type)
                      (lambda (#:r textual-output-port #:wr)
                        (put-string textual-output-port "#<type truthy>")))))))

  (module  (make-opaque-type
            opaque-type?
            opaque-type-label)

    (define-record-type opaque-type
      [parent type]
      [fields label]
      [protocol (lambda (new)
                  (lambda (label)
                    (meta-cond [(fx= (debug-level) 3) (assert (symbol? label))])
                    (force method-initialization)
                    ((new) label)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor opaque-type)
                      (lambda (a b #:e?) (symbol=? (opaque-type-label a) (opaque-type-label b))))

                    (record-type-hash-procedure (record-type-descriptor opaque-type)
                      (lambda (r #:hash) (symbol-hash (opaque-type-label r))))

                    (record-writer (record-type-descriptor opaque-type)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#<type opaque ")
                        (wr (opaque-type-label r) textual-output-port)
                        (put-char textual-output-port #\>)))))))

  (module  (make-rtd-type
            rtd-type?
            rtd-type-rtd)

    (define-record-type rtd-type
      [parent type]
      [fields rtd]
      [protocol (lambda (new)
                  (lambda (rtd)
                    (meta-cond [(fx= (debug-level) 3) (assert (record-type-descriptor? rtd))])
                    (force method-initialization)
                    ((new) rtd)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor rtd-type)
                      (lambda (a b #:e?) (eq? (rtd-type-rtd a) (rtd-type-rtd b))))

                    (record-type-hash-procedure (record-type-descriptor rtd-type)
                      (lambda (r #:hash) (symbol-hash (record-type-uid (rtd-type-rtd r)))))

                    (record-writer (record-type-descriptor rtd-type)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#<type rtd ")
                        (wr (record-type-uid (rtd-type-rtd r)) textual-output-port)
                        (put-char textual-output-port #\>)))))))

  (module  (make-vector-type
            vector-type?
            vector-type-label
            vector-type-size)

    (define-record-type vector-type
      [parent type]
      [fields label size]
      [protocol (lambda (new)
                  (lambda (label size)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (memq label '(byte fixnum flonum generic)))
                                  (when size
                                    (assert (fixnum? size))
                                    (assert (fxnonnegative? size)))])
                    (force method-initialization)
                    ((new) label size)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor vector-type)
                      (lambda (a b e?) (and (symbol=? (vector-type-label a) (vector-type-label b))
                                            (e? (vector-type-size a) (vector-type-size b)))))

                    (record-type-hash-procedure (record-type-descriptor vector-type)
                      (lambda (r hash) (hash (cons (vector-type-label r) (vector-type-size r)))))

                    (record-writer (record-type-descriptor vector-type)
                      (lambda (r textual-output-port wr)
                        (case (vector-type-label r)
                          [byte (put-string textual-output-port "#<type bytevector")]
                          [fixnum (put-string textual-output-port "#<type fxvector")]
                          [flonum (put-string textual-output-port "#<type flvector")]
                          [generic (put-string textual-output-port "#<type vector")])
                        (when (vector-type-size r)
                          (put-char textual-output-port #\space)
                          (wr (vector-type-size r) textual-output-port))
                        (put-char textual-output-port #\>)))))))

  (define (generic-vector-type? x) (and (vector-type? x) (eq? (vector-type-label x) 'generic)))
  (define (fixnum-vector-type? x) (and (vector-type? x) (eq? (vector-type-label x) 'fixnum)))
  (define (flonum-vector-type? x) (and (vector-type? x) (eq? (vector-type-label x) 'flonum)))
  (define (byte-vector-type? x) (and (vector-type? x) (eq? (vector-type-label x) 'byte)))

  (module  (make-hash-set-type
            hash-set-type?
            hash-set-type-known-items)

    (define-record-type hash-set-type
      [parent type]
      [fields known-items]
      [protocol (lambda (new)
                  (lambda (known-items)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (hash-map? known-items))
                                  (hash-map-for-each known-items
                                    (lambda (known-item is-present)
                                      (assert (not (type? known-item)))
                                      (assert (boolean? is-present))))])
                    (force method-initialization)
                    ((new) known-items)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor hash-set-type)
                      (lambda (a b e?) (e? (hash-set-type-known-items a) (hash-set-type-known-items b))))

                    (record-type-hash-procedure (record-type-descriptor hash-set-type)
                      (lambda (r hash) (hash (hash-set-type-known-items r))))

                    (record-writer (record-type-descriptor hash-set-type)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#<type hash-set")
                        (hash-map-for-each (hash-set-type-known-items r)
                          (lambda (known-item is-present)
                            (put-string textual-output-port " [")
                            (wr known-item textual-output-port)
                            (put-char textual-output-port #\space)
                            (wr is-present textual-output-port)
                            (put-char textual-output-port #\])))
                        (put-char textual-output-port #\>)))))))

  (module  (make-hash-map-type
            hash-map-type?
            hash-map-type-known-items)

    (define-record-type hash-map-type
      [parent type]
      [fields known-items]
      [protocol (lambda (new)
                  (lambda (known-items)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (hash-map? known-items))
                                  (hash-map-for-each known-items
                                    (lambda (known-item is-present)
                                      (assert (not (type? known-item)))
                                      (assert (boolean? is-present))))])
                    (force method-initialization)
                    ((new) known-items)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor hash-map-type)
                      (lambda (a b e?) (e? (hash-map-type-known-items a) (hash-map-type-known-items b))))

                    (record-type-hash-procedure (record-type-descriptor hash-map-type)
                      (lambda (r hash) (hash (hash-map-type-known-items r))))

                    (record-writer (record-type-descriptor hash-map-type)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#<type hash-map")
                        (hash-map-for-each (hash-map-type-known-items r)
                          (lambda (known-item is-present)
                            (put-string textual-output-port " [")
                            (wr known-item textual-output-port)
                            (put-char textual-output-port #\space)
                            (wr is-present textual-output-port)
                            (put-char textual-output-port #\])))
                        (put-char textual-output-port #\>)))))))

  (module  (make-union-type
            union-type?
            union-type-alternatives
            union-type-value-alternatives)

    (define-record-type union-type
      [parent type]
      [fields alternatives value-alternatives]
      [protocol (lambda (new)
                  (lambda  (alternatives value-alternatives)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (hash-set? alternatives))
                                  (hash-set-for-each alternatives
                                    (lambda (type-alternative)
                                      (assert (type? type-alternative))
                                      (assert (not (union-type? type-alternative)))))
                                  (assert (hash-set? value-alternatives))
                                  (hash-set-for-each value-alternatives
                                    (lambda (value-alternative)
                                      (assert (not (type? value-alternative)))
                                      (hash-set-for-each alternatives
                                        (lambda (type-alternative)
                                          (assert (not (default-type-predicate type-alternative value-alternative)))))))
                                  (let loop ([alternatives (hash-set->list alternatives)])
                                    (unless (null? alternatives)
                                      (for-each (lambda (type-alternative)
                                                  (assert (not (default-type-unifier type-alternative (car alternatives)))))
                                                (cdr alternatives))
                                      (loop (cdr alternatives))))])
                    (force method-initialization)
                    ((new) alternatives value-alternatives)))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor union-type)
                      (lambda (a b e?) (and (e? (union-type-value-alternatives a) (union-type-value-alternatives b))
                                            (e? (union-type-alternatives a) (union-type-alternatives b)))))

                    (record-type-hash-procedure (record-type-descriptor union-type)
                      (lambda (r hash) (hash (cons (union-type-value-alternatives r) (union-type-alternatives r)))))

                    (record-writer (record-type-descriptor union-type)
                      (lambda (r textual-output-port wr)
                        (put-string textual-output-port "#<type union")
                        (hash-set-for-each (union-type-alternatives r)
                          (lambda (opaque-type-alternative)
                            (put-char textual-output-port #\space)
                            (wr opaque-type-alternative textual-output-port)))
                        (hash-set-for-each (union-type-value-alternatives r)
                          (lambda (value-alternative)
                            (put-char textual-output-port #\space)
                            (wr value-alternative textual-output-port)))
                        (put-char textual-output-port #\>)))))))

  (define (union-of item . items)
    (let*-values ([(types items) (partition type? (cons item items))]
                  [(types items)
                    (~> (fold-left
                          (lambda (types/items type)
                            (meta-cond [(fx= (debug-level) 3) (assert (type? type))])
                            (let ([types (car types/items)]
                                  [items (cdr types/items)])
                              (if (union-type? type)
                                  (cons (hash-set-union types (union-type-alternatives type))
                                        (hash-set-union items (union-type-value-alternatives type)))
                                  (cons (hash-set-insert types type) items))))
                          (cons (hash-set) (apply hash-set items))
                          types)
                        (values (hash-set->list (car <>)) (cdr <>)))]
                  [(truthy-types types) (partition truthy-type? types)]
                  [(opaque-types types) (partition opaque-type? types)]
                  [(rtd-types types) (partition rtd-type? types)]
                  [(hash-set-types types) (partition hash-set-type? types)]
                  [(hash-map-types types) (partition hash-map-type? types)]
                  [(vector-types types) (partition vector-type? types)]
                  [(generic-vector-types vector-types) (partition generic-vector-type? vector-types)]
                  [(fixnum-vector-types vector-types) (partition fixnum-vector-type? vector-types)]
                  [(flonum-vector-types vector-types) (partition flonum-vector-type? vector-types)]
                  [(byte-vector-types vector-types) (partition byte-vector-type? vector-types)])
      (meta-cond [(fx= (debug-level) 3)
                    (assert (null? types))
                    (assert (null? vector-types))])
      (let ([ts (if (null? truthy-types)
                    (~> (apply hash-set opaque-types)
                        (apply hash-set-insert <> rtd-types)
                        (if (null? hash-set-types)
                            <>
                            (hash-set-insert <>
                              (make-hash-set-type
                                (fold-left
                                  (lambda (acc t)
                                    (meta-cond [(fx= (debug-level) 3)
                                                  (assert (hash-map? acc))
                                                  (assert (hash-set-type? t))])
                                    (hash-map-fold acc (hash-map)
                                      (lambda (acc k v)
                                        (cond [(hash-map-lookup (hash-set-type-known-items t) k) =>
                                                (lambda (k/v)
                                                  (if (boolean=? (cdr k/v) v)
                                                      (hash-map-insert acc k/v)
                                                      acc))]
                                              [else acc]))))
                                  (hash-set-type-known-items (car hash-set-types))
                                  (cdr hash-set-types)))))
                        (if (null? hash-map-types)
                            <>
                            (hash-set-insert <>
                              (make-hash-map-type
                                (fold-left
                                  (lambda (acc t)
                                    (meta-cond [(fx= (debug-level) 3)
                                                  (assert (hash-map? acc))
                                                  (assert (hash-map-type? t))])
                                    (hash-map-fold acc (hash-map)
                                      (lambda (acc k v)
                                        (cond [(hash-map-lookup (hash-map-type-known-items t) k) =>
                                                (lambda (k/v)
                                                  (if (boolean=? (cdr k/v) v)
                                                      (hash-map-insert acc k/v)
                                                      acc))]
                                              [else acc]))))
                                  (hash-map-type-known-items (car hash-map-types))
                                  (cdr hash-map-types)))))
                        (if (exists (lambda (t) (not (vector-type-size t))) generic-vector-types)
                            (hash-set-insert <> (generic-vector-type))
                            (apply hash-set-insert <> generic-vector-types))
                        (if (exists (lambda (t) (not (vector-type-size t))) fixnum-vector-types)
                            (hash-set-insert <> (fxvector-type))
                            (apply hash-set-insert <> fixnum-vector-types))
                        (if (exists (lambda (t) (not (vector-type-size t))) flonum-vector-types)
                            (hash-set-insert <> (flvector-type))
                            (apply hash-set-insert <> flonum-vector-types))
                        (if (exists (lambda (t) (not (vector-type-size t))) byte-vector-types)
                            (hash-set-insert <> (bytevector-type))
                            (apply hash-set-insert <> byte-vector-types)))
                    (hash-set truthy-type))])
        (let ([xs (hash-set-fold items (hash-set)
                  (lambda (acc x)
                    (if (hash-set-exists ts (lambda (t) (default-type-predicate t x)))
                        acc
                        (hash-set-insert acc x))))])
          (meta-cond [(fx= (debug-level) 3) (assert (fxpositive? (fx+ (hash-set-size ts) (hash-set-size xs))))])
          (if (and (fxzero? (hash-set-size xs)) (fx= (hash-set-size ts) 1))
              (car (hash-set->list ts))
              (make-union-type ts xs))))))

  (define truthy-type (make-truthy-type))
  (define pair-type (make-opaque-type 'pair))
  (define symbol-type (make-opaque-type 'symbol))
  (define string-type (make-opaque-type 'string))
  (define char-type (make-opaque-type 'char))
  (define positive-float-type (make-opaque-type 'positive-float))
  (define negative-float-type (make-opaque-type 'negative-float))
  (define positive-integer-type (make-opaque-type 'positive-integer))
  (define negative-integer-type (make-opaque-type 'negative-integer))

  (define generic-vector-type
    (case-lambda
      [() (make-vector-type 'generic #f)]
      [(size) (make-vector-type 'generic size)]))

  (define bytevector-type
    (case-lambda
      [() (make-vector-type 'byte #f)]
      [(size) (make-vector-type 'byte size)]))

  (define fxvector-type
    (case-lambda
      [() (make-vector-type 'fixnum #f)]
      [(size) (make-vector-type 'fixnum size)]))

  (define flvector-type
    (case-lambda
      [() (make-vector-type 'flonum #f)]
      [(size) (make-vector-type 'flonum size)]))

  (define (default-type-unifier t0 t1)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t0))
                  (assert (type? t1))])
    (cond [(equal? t0 t1) t0]
          [(and (vector-type? t0) (vector-type? t1))
            (cond [(not (equal? (vector-type-label t0) (vector-type-label t1))) #f]
                  [(not (vector-type-size t0)) t1]
                  [(not (vector-type-size t1)) t0]
                  [else #f])]
          [(and (hash-set-type? t0) (hash-set-type? t1))
            (let-values ([(t0 t1) (if (fx<= (hash-map-size (hash-set-type-known-items t0))
                                            (hash-map-size (hash-set-type-known-items t1)))
                                      (values t0 t1)
                                      (values t1 t0))])
              (and
                (hash-map-for-all (hash-set-type-known-items t0)
                  (lambda (k v)
                    (cond [(hash-map-lookup (hash-set-type-known-items t1) k) => (lambda (k/v) (boolean=? (cdr k/v) v))]
                          [else #t])))
                (make-hash-set-type
                  (hash-map-fold (hash-set-type-known-items t0) (hash-set-type-known-items t1)
                    (lambda (acc k v) (hash-map-insert acc (cons k v)))))))]
          [(and (hash-map-type? t0) (hash-map-type? t1))
            (let-values ([(t0 t1) (if (fx<= (hash-map-size (hash-map-type-known-items t0))
                                            (hash-map-size (hash-map-type-known-items t1)))
                                      (values t0 t1)
                                      (values t1 t0))])
              (and
                (hash-map-for-all (hash-map-type-known-items t0)
                  (lambda (k v)
                    (cond [(hash-map-lookup (hash-map-type-known-items t1) k) => (lambda (k/v) (boolean=? (cdr k/v) v))]
                          [else #t])))
                (make-hash-map-type
                  (hash-map-fold (hash-map-type-known-items t0) (hash-map-type-known-items t1)
                    (lambda (acc k v) (hash-map-insert acc (cons k v)))))))]
          [(and (truthy-type? t0) (union-type? t1))
            (cond [(hash-set-contains? (union-type-alternatives t1) truthy-type) truthy-type]
                  [else
                    (let ([ts (union-type-alternatives t1)]
                          [xs (hash-set-delete (union-type-value-alternatives t1) #f)])
                      (if (and (fxzero? (hash-set-size xs)) (fx= (hash-set-size ts) 1))
                          (car (hash-set->list ts))
                          (make-union-type ts xs)))])]
          [(truthy-type? t0) t1]
          [(truthy-type? t1) (default-type-unifier t1 t0)]
          [(and (union-type? t0) (union-type? t1))
            (let ([ts (hash-set-fold (union-type-alternatives t0) (hash-set)
                        (lambda (ts-acc t0)
                          (hash-set-fold (union-type-alternatives t1) ts-acc
                            (lambda (ts-acc t1)
                              (cond [(default-type-unifier t0 t1) =>
                                      (lambda (t) (hash-set-insert ts-acc t))]
                                    [else ts-acc])))))]
                  [xs (~> (hash-set)
                          (hash-set-fold (union-type-value-alternatives t0) <>
                            (lambda (xs-acc x)
                              (if (hash-set-contains? (union-type-value-alternatives t1) x)
                                  (hash-set-insert xs-acc x)
                                  xs-acc)))
                          (hash-set-fold (union-type-value-alternatives t0) <>
                            (lambda (xs-acc x)
                              (hash-set-fold (union-type-alternatives t1) xs-acc
                                (lambda (xs-acc t)
                                  (if (default-type-predicate t x)
                                      (hash-set-insert xs-acc x)
                                      xs-acc)))))
                          (hash-set-fold (union-type-value-alternatives t1) <>
                            (lambda (xs-acc x)
                              (hash-set-fold (union-type-alternatives t0) xs-acc
                                (lambda (xs-acc t)
                                  (if (default-type-predicate t x)
                                      (hash-set-insert xs-acc x)
                                      xs-acc))))))])
              (make-union-type ts xs))]
          [(union-type? t0)
            (let ([ts (hash-set-fold (union-type-alternatives t0) (hash-set)
                        (lambda (acc t0)
                          (cond [(default-type-unifier t0 t1) => (lambda (t) (hash-set-insert acc t))]
                                [else acc])))]
                  [xs (hash-set-fold (union-type-value-alternatives t0) (hash-set)
                        (lambda (acc x)
                          (if (default-type-predicate t1 x)
                              (hash-set-insert acc x)
                              acc)))])
              (cond [(and (fxzero? (hash-set-size xs)) (fx= (hash-set-size ts) 1)) (car (hash-set->list ts))]
                    [(or (fxpositive? (hash-set-size xs)) (fx>= (hash-set-size ts) 2)) (make-union-type ts xs)]
                    [else #f]))]
          [(union-type? t1) (default-type-unifier t1 t0)]
          [else #f]))

  (define (default-type-predicate t x)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t))
                  (assert (not (type? x)))
                  (assert (not (procedure? x)))])
    (cond [(eq? t pair-type) (pair? x)]
          [(eq? t symbol-type) (symbol? x)]
          [(eq? t string-type) (string? x)]
          [(eq? t char-type) (char? x)]
          [(eq? t positive-float-type) (and (real? x) (inexact? x) (positive? x))]
          [(eq? t negative-float-type) (and (real? x) (inexact? x) (negative? x))]
          [(eq? t positive-integer-type) (and (real? x) (exact? x) (integer? x) (positive? x))]
          [(eq? t negative-integer-type) (and (real? x) (exact? x) (integer? x) (negative? x))]
          [(truthy-type? t) (not (not x))]
          [(rtd-type? t) (and (record? x) ((record-predicate (rtd-type-rtd t)) x))]
          [(vector-type? t)
            (case (vector-type-label t)
              [byte
                (and (bytevector? x)
                  (cond [(vector-type-size t) => (lambda (size) (= (bytevector-length x) size))]
                        [else #t]))]
              [fixnum
                (and (fxvector? x)
                  (cond [(vector-type-size t) => (lambda (size) (= (fxvector-length x) size))]
                        [else #t]))]
              [flonum
                (and (flvector? x)
                  (cond [(vector-type-size t) => (lambda (size) (= (flvector-length x) size))]
                        [else #t]))]
              [generic
                (and (vector? x)
                  (cond [(vector-type-size t) => (lambda (size) (= (vector-length x) size))]
                        [else #t]))])]
          [(hash-set-type? t)
            (and (hash-set? x)
              (hash-map-for-all (hash-set-type-known-items t)
                (lambda (k v) (boolean=? (hash-set-contains? x k) v))))]
          [(hash-map-type? t)
            (and (hash-map? x)
              (hash-map-for-all (hash-map-type-known-items t)
                (lambda (k v) (if (hash-map-lookup x k) v (not v)))))]
          [(union-type? t)
            (or (hash-set-exists (union-type-value-alternatives t) (lambda (y) (equal? x y)))
                (hash-set-exists (union-type-alternatives t) (lambda (t) (default-type-predicate t x))))]
          [else (assertion-violationf 'default-type-predicate "unknown type ~s" t)])))
