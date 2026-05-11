#!chezscheme

(library (unification types)
  (export default-type-unifier
          default-type-predicate
          symbol-type
          gensym-symbol-type
          nongensym-symbol-type
          make-number-type
          number-type
          integer-type
          float-type
          negative-integer-type
          positive-integer-type
          nonpositive-integer-type
          nonnegative-integer-type
          nonpositive-float-type
          nonnegative-float-type
          char-type
          string-type
          boolean-type
          make-list-type
          make-vector-type
          make-fxvector-type
          make-flvector-type
          make-bytevector-type
          make-union-type)

  (import (chezscheme)
          (unification core)
          (only (utilities) option ~>)
          (dbg))

  (define-syntax unbound (identifier-syntax '#:unbound))

  (define (unbound? x) (eq? x unbound))
  (define (bound? x) (not (eq? x unbound)))

  (module (make-symbol-type symbol-type? symbol-type-gensym?)
    (define-record-type symbol-type
      [parent type]
      [fields gensym?]
      [protocol (lambda (new)
                  (rec make-symbol-type
                    (case-lambda
                      [() (make-symbol-type unbound)]
                      [(gensym?)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (or (unbound? gensym?)
                                                  (boolean? gensym?)))])
                        (force method-initialization)
                        ((new) gensym?)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor symbol-type)
                      (lambda (a b e?) (e? (symbol-type-gensym? a) (symbol-type-gensym? b))))))))

  (define symbol-type (make-symbol-type))
  (define gensym-symbol-type (make-symbol-type #t))
  (define nongensym-symbol-type (make-symbol-type #f))

  (module  (make-number-type
            number-type?
            number-type-exact?
            number-type-lower-bound
            number-type-upper-bound)

    (define-record-type number-type
      [parent type]
      [fields exact? lower-bound upper-bound]
      [protocol (lambda (new)
                  (rec make-number-type
                    (case-lambda
                      [() (make-number-type unbound)]
                      [(exct?) (make-number-type exct? unbound unbound)]
                      [(exct? lower-bound upper-bound)
                        (meta-cond [(fx= (debug-level) 3)
                                      (unless (unbound? exct?)
                                        (assert (boolean? exct?)))
                                      (cond [(unbound? exct?)
                                              (assert (unbound? lower-bound))
                                              (assert (unbound? upper-bound))]
                                            [exct?
                                              (unless (unbound? lower-bound)
                                                (assert (real? lower-bound))
                                                (assert (exact? lower-bound))
                                                (assert (integer? lower-bound)))
                                              (unless (unbound? upper-bound)
                                                (assert (real? upper-bound))
                                                (assert (exact? upper-bound))
                                                (assert (integer? upper-bound)))]
                                            [else
                                              (unless (unbound? lower-bound)
                                                (assert (real? lower-bound))
                                                (assert (inexact? lower-bound)))
                                              (unless (unbound? upper-bound)
                                                (assert (real? upper-bound))
                                                (assert (inexact? upper-bound)))])
                                      (when (and (not (unbound? lower-bound)) (not (unbound? upper-bound)))
                                        (assert (<= lower-bound upper-bound)))])
                        (force method-initialization)
                        ((new) exct? lower-bound upper-bound)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor number-type)
                      (lambda (a b e?) (and (e? (number-type-exact? a) (number-type-exact? b))
                                            (e? (number-type-lower-bound a) (number-type-lower-bound b))
                                            (e? (number-type-upper-bound a) (number-type-upper-bound b)))))))))

  (define number-type (make-number-type))
  (define integer-type (make-number-type #t))
  (define float-type (make-number-type #f))
  (define negative-integer-type (make-number-type #t unbound -1))
  (define positive-integer-type (make-number-type #t 1 unbound))
  (define nonpositive-integer-type (make-number-type #t unbound 0))
  (define nonnegative-integer-type (make-number-type #t 0 unbound))
  (define nonpositive-float-type (make-number-type #f unbound 0.0))
  (define nonnegative-float-type (make-number-type #f 0.0 unbound))

  (module (make-char-type char-type?)
    (define-record-type char-type
      [parent type]
      [protocol (lambda (new) (new))]))

  (define char-type (make-char-type))

  (module (make-string-type string-type?)
    (define-record-type string-type
      [parent type]
      [protocol (lambda (new) (new))]))

  (define string-type (make-string-type))

  (module (make-boolean-type boolean-type?)
    (define-record-type boolean-type
      [parent type]
      [protocol (lambda (new) (new))]))

  (define boolean-type (make-boolean-type))

  (module (make-list-type list-type? list-type-of)
    (define-record-type list-type
      [parent type]
      [fields of]
      [protocol (lambda (new)
                  (rec make-list-type
                    (case-lambda
                      [() (make-list-type #f)]
                      [(of)
                        (meta-cond [(fx= (debug-level) 3) (when of (assert (type? of)))])
                        (force method-initialization)
                        ((new) of)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor list-type)
                      (lambda (a b e?) (e? (list-type-of a) (list-type-of b))))))))

  (module  (make-vector-type
            vector-type?
            vector-type-of
            vector-type-size-lower-bound
            vector-type-size-upper-bound)

    (define-record-type vector-type
      [parent type]
      [fields of size-lower-bound size-upper-bound]
      [protocol (lambda (new)
                  (rec make-vector-type
                    (case-lambda
                      [() (make-vector-type #f)]
                      [(of) (make-vector-type of 0)]
                      [(of size-lower-bound) (make-vector-type of size-lower-bound unbound)]
                      [(of size-lower-bound size-upper-bound)
                        (meta-cond [(fx= (debug-level) 3)
                                      (when of (assert (type? of)))
                                      (assert (fixnum? size-lower-bound))
                                      (assert (fxnonnegative? size-lower-bound))
                                      (unless (unbound? size-upper-bound)
                                        (assert (fixnum? size-upper-bound))
                                        (assert (fx<= size-lower-bound size-upper-bound)))])
                        (force method-initialization)
                        ((new) of size-lower-bound size-upper-bound)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor vector-type)
                      (lambda (a b e?) (and (e? (vector-type-size-lower-bound a) (vector-type-size-lower-bound b))
                                            (e? (vector-type-size-upper-bound a) (vector-type-size-upper-bound b))
                                            (e? (vector-type-of a) (vector-type-of b)))))))))

  (module  (make-fxvector-type
            fxvector-type?
            fxvector-type-size-lower-bound
            fxvector-type-size-upper-bound)

    (define-record-type fxvector-type
      [parent type]
      [fields size-lower-bound size-upper-bound]
      [protocol (lambda (new)
                  (rec make-fxvector-type
                    (case-lambda
                      [() (make-fxvector-type 0)]
                      [(size-lower-bound) (make-fxvector-type size-lower-bound unbound)]
                      [(size-lower-bound size-upper-bound)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (fixnum? size-lower-bound))
                                      (assert (fxnonnegative? size-lower-bound))
                                      (unless (unbound? size-upper-bound)
                                        (assert (fixnum? size-upper-bound))
                                        (assert (fx<= size-lower-bound size-upper-bound)))])
                        (force method-initialization)
                        ((new) size-lower-bound size-upper-bound)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor fxvector-type)
                      (lambda (a b e?) (and (e? (fxvector-type-size-lower-bound a) (fxvector-type-size-lower-bound b))
                                            (e? (fxvector-type-size-upper-bound a) (fxvector-type-size-upper-bound b)))))))))

  (module  (make-flvector-type
            flvector-type?
            flvector-type-size-lower-bound
            flvector-type-size-upper-bound)

    (define-record-type flvector-type
      [parent type]
      [fields size-lower-bound size-upper-bound]
      [protocol (lambda (new)
                  (rec make-flvector-type
                    (case-lambda
                      [() (make-flvector-type 0)]
                      [(size-lower-bound) (make-flvector-type size-lower-bound unbound)]
                      [(size-lower-bound size-upper-bound)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (fixnum? size-lower-bound))
                                      (assert (fxnonnegative? size-lower-bound))
                                      (unless (unbound? size-upper-bound)
                                        (assert (fixnum? size-upper-bound))
                                        (assert (fx<= size-lower-bound size-upper-bound)))])
                        (force method-initialization)
                        ((new) size-lower-bound size-upper-bound)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor flvector-type)
                      (lambda (a b e?) (and (e? (flvector-type-size-lower-bound a) (flvector-type-size-lower-bound b))
                                            (e? (flvector-type-size-upper-bound a) (flvector-type-size-upper-bound b)))))))))

  (module  (make-bytevector-type
            bytevector-type?
            bytevector-type-size-lower-bound
            bytevector-type-size-upper-bound)

    (define-record-type bytevector-type
      [parent type]
      [fields size-lower-bound size-upper-bound]
      [protocol (lambda (new)
                  (rec make-bytevector-type
                    (case-lambda
                      [() (make-bytevector-type 0)]
                      [(size-lower-bound) (make-bytevector-type size-lower-bound unbound)]
                      [(size-lower-bound size-upper-bound)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (fixnum? size-lower-bound))
                                      (assert (fxnonnegative? size-lower-bound))
                                      (unless (unbound? size-upper-bound)
                                        (assert (fixnum? size-upper-bound))
                                        (assert (fx<= size-lower-bound size-upper-bound)))])
                        (force method-initialization)
                        ((new) size-lower-bound size-upper-bound)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor bytevector-type)
                      (lambda (a b e?) (and (e? (bytevector-type-size-lower-bound a) (bytevector-type-size-lower-bound b))
                                            (e? (bytevector-type-size-upper-bound a) (bytevector-type-size-upper-bound b)))))))))

  (module  (make-union-type
            union-type?
            union-type-alternatives
            union-type-items)

    (define-record-type union-type
      [parent type]
      [fields alternatives items]
      [protocol (lambda (new)
                  (rec make-union-type
                    (case-lambda
                      [(alternatives items)
                        (meta-cond [(fx= (debug-level) 3)
                                      (assert (list? alternatives))
                                      (assert (list? items))
                                      (when (null? alternatives) (assert (pair? items)))
                                      (when (null? items) (assert (pair? alternatives)))
                                      (for-each (lambda (alternative)
                                                  (assert (type? alternative))
                                                  (assert (not (union-type? alternative))))
                                                alternatives)
                                      (for-each (lambda (item)
                                                  (assert (not (type? item)))
                                                  (assert (not (exists (lambda (alternative) (default-type-predicate alternative item initial-state)) alternatives))))
                                                items)
                                      (let loop ([alternatives alternatives])
                                        (unless (null? alternatives)
                                          (assert (for-all (lambda (alternative) (not (default-type-unifier (car alternatives) alternative))) (cdr alternatives)))
                                          (loop (cdr alternatives))))])
                        (force method-initialization)
                        ((new) alternatives items)])))])

    (define method-initialization
      (delay (begin (record-type-equal-procedure (record-type-descriptor union-type)
                      (lambda (a b e?) (and (= (length (union-type-alternatives a)) (length (union-type-alternatives b)))
                                            (for-all (lambda (x) (exists (lambda (y) (e? x y)) (union-type-alternatives b))) (union-type-alternatives a))
                                            (= (length (union-type-items a)) (length (union-type-items b)))
                                            (for-all (lambda (x) (exists (lambda (y) (e? x y)) (union-type-items b))) (union-type-items a)))))))))

  ; TODO Replace sub types with unions?
  ; TODO No ranges, just use negative, positive and unions for nonnegative etc

  (define (default-type-unifier t0 t1)
    (cond [(equal? t0 t1) t0]
          [(and (symbol-type? t0) (symbol-type? t1))
            (cond [(unbound? (symbol-type-gensym? t0)) t1]
                  [(unbound? (symbol-type-gensym? t1)) t0]
                  [else #f])]
          [(and (number-type? t0) (number-type? t1))
            (cond [(unbound? (number-type-exact? t0)) t1]
                  [(unbound? (number-type-exact? t1)) t0]
                  [else
                    (and (boolean=? (number-type-exact? t0) (number-type-exact? t1))
                      (let ([new-lower-bound
                              (cond [(unbound? (number-type-lower-bound t0)) (number-type-lower-bound t1)]
                                    [(unbound? (number-type-lower-bound t1)) (number-type-lower-bound t0)]
                                    [else (max (number-type-lower-bound t0) (number-type-lower-bound t1))])]
                            [new-upper-bound
                              (cond [(unbound? (number-type-upper-bound t0)) (number-type-upper-bound t1)]
                                    [(unbound? (number-type-upper-bound t1)) (number-type-upper-bound t0)]
                                    [else (min (number-type-upper-bound t0) (number-type-upper-bound t1))])])
                        (and
                          (if (and (bound? new-lower-bound) (bound? new-upper-bound))
                              (>= new-upper-bound new-lower-bound))
                          (make-number-type
                            (number-type-exact? t0)
                            new-lower-bound
                            new-upper-bound))))])]
          [(and (list-type? t0) (list-type? t1))
            (cond [(not (list-type-of t0)) t1]
                  [(not (list-type-of t1)) t0]
                  [else (cond [((type-unifier) (list-type-of t0) (list-type-of t1)) => make-list-type]
                              [else #f])])]
          [(and (vector-type? t0) (vector-type? t1))
            (option ?
              (let ([of (if (and (vector-type-of t0) (vector-type-of t1))
                            (? ((type-unifier) (vector-type-of t0) (vector-type-of t1)))
                            (or (vector-type-of t0) (vector-type-of t1)))]
                    [lb (fxmax (vector-type-size-lower-bound t0) (vector-type-size-lower-bound t1))]
                    [ub (cond [(unbound? (vector-type-size-upper-bound t0)) (vector-type-size-upper-bound t1)]
                              [(unbound? (vector-type-size-upper-bound t1)) (vector-type-size-upper-bound t0)]
                              [else (fxmin (vector-type-size-upper-bound t0) (vector-type-size-upper-bound t1))])])
              (and (or (unbound? ub) (fx<= lb ub)) (make-vector-type of lb ub))))]
          [(and (fxvector-type? t0) (fxvector-type? t1))
            (option ?
              (let ([lb (fxmax (fxvector-type-size-lower-bound t0) (fxvector-type-size-lower-bound t1))]
                    [ub (cond [(unbound? (fxvector-type-size-upper-bound t0)) (fxvector-type-size-upper-bound t1)]
                              [(unbound? (fxvector-type-size-upper-bound t1)) (fxvector-type-size-upper-bound t0)]
                              [else (fxmin (fxvector-type-size-upper-bound t0) (fxvector-type-size-upper-bound t1))])])
              (and (or (unbound? ub) (fx<= lb ub)) (make-fxvector-type lb ub))))]
          [(and (flvector-type? t0) (flvector-type? t1))
            (option ?
              (let ([lb (fxmax (flvector-type-size-lower-bound t0) (flvector-type-size-lower-bound t1))]
                    [ub (cond [(unbound? (flvector-type-size-upper-bound t0)) (flvector-type-size-upper-bound t1)]
                              [(unbound? (flvector-type-size-upper-bound t1)) (flvector-type-size-upper-bound t0)]
                              [else (fxmin (flvector-type-size-upper-bound t0) (flvector-type-size-upper-bound t1))])])
              (and (or (unbound? ub) (fx<= lb ub)) (make-flvector-type lb ub))))]
          [(and (bytevector-type? t0) (bytevector-type? t1))
            (option ?
              (let ([lb (fxmax (bytevector-type-size-lower-bound t0) (bytevector-type-size-lower-bound t1))]
                    [ub (cond [(unbound? (bytevector-type-size-upper-bound t0)) (bytevector-type-size-upper-bound t1)]
                              [(unbound? (bytevector-type-size-upper-bound t1)) (bytevector-type-size-upper-bound t0)]
                              [else (fxmin (bytevector-type-size-upper-bound t0) (bytevector-type-size-upper-bound t1))])])
              (and (or (unbound? ub) (fx<= lb ub)) (make-bytevector-type lb ub))))]
          [(and (union-type? t0) (union-type? t1))
            (let ([ts
                    (fold-left
                      (lambda (acc t0)
                        (fold-left
                          (lambda (acc t1)
                            (cond [(default-type-unifier t0 t1) => (lambda (t) (cons t acc))]
                                  [else acc]))
                          acc (union-type-alternatives t1)))
                      '()
                      (union-type-alternatives t0))])
              (let ([xs (append (~> '()
                                    (fold-left
                                      (lambda (acc t)
                                        (fold-left
                                          (lambda (acc item) (if (default-type-predicate t item initial-state) (cons item acc) acc))
                                          acc (union-type-items t1)))
                                      <> (union-type-alternatives t0))
                                    (fold-left
                                      (lambda (acc t)
                                        (fold-left
                                          (lambda (acc item) (if (default-type-predicate t item initial-state) (cons item acc) acc))
                                          acc (union-type-items t0)))
                                      <> (union-type-alternatives t1))
                                    (fold-left
                                      (lambda (acc item)
                                        (cond [(member item acc) acc]
                                              [(member item (union-type-items t1)) (cons item acc)]
                                              [else acc]))
                                      <> (union-type-items t0))))])
                (meta-cond [(fx= (debug-level) 3) (for-each (lambda (t) (assert (type? t))
                                                                        (assert (not (union-type? t))))
                                                            ts)])
                (if (null? xs)
                    (cond [(null? ts) todo]
                          [(null? (cdr ts)) (car ts)]
                          [else (make-union-type ts '())])
                    (make-union-type ts xs))))]
          [(union-type? t0) (default-type-unifier t1 t0)]
          [(union-type? t1)
            (let ([ts (fold-left
                        (lambda (acc t1)
                          (cond [(default-type-unifier t0 t1) => (lambda (t) (if (member t acc) acc (cons t acc)))]
                                [else acc]))
                        '() (union-type-alternatives t1))]
                  [xs (fold-left
                        (lambda (acc item)
                          (if (default-type-predicate t0 item initial-state)
                              (cons item acc)
                              acc))
                        '() (union-type-items t1))])
              (if (null? xs)
                  (cond [(null? ts) #f]
                        [(null? (cdr ts)) (car ts)]
                        [else (make-union-type ts '())])
                  (make-union-type ts xs)))]
          [else #f]))

  (define (default-type-predicate t x state)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (type? t))
                  (assert (state? state))])
    (cond [(boolean-type? t) (and (boolean? x) state)]
          [(symbol-type? t)
            (and (symbol? x)
              (or (unbound? (symbol-type-gensym? t))
                  (if (symbol-type-gensym? t)
                      (gensym? x)
                      (not (gensym? x))))
              state)]
          [(number-type? t)
            (and (real? x)
              (or (unbound? (number-type-exact? t))
                  (and
                    (boolean=? (number-type-exact? t) (exact? x))
                    (or (unbound? (number-type-lower-bound t))
                        (>= x (number-type-lower-bound t)))
                    (or (unbound? (number-type-upper-bound t))
                        (>= (number-type-upper-bound t) x))))
              state)]
          [(list-type? t)
            (cond [(null? x) state]
                  [(pair? x)
                    (if (list-type-of t)
                        (type-of (car x) (list-type-of t) (type-of (cdr x) t state))
                        (type-of (cdr x) t state))]
                  [else #f])]
          [(vector-type? t)
            (and
              (vector? x)
              (fx<= (vector-type-size-lower-bound t) (vector-length x))
              (or (unbound? (vector-type-size-upper-bound t))
                  (fx<= (vector-length x) (vector-type-size-upper-bound t)))
              (if (vector-type-of t)
                  (do ([i 0 (fx1+ i)] [state state (type-of (vector-ref x i) (vector-type-of t) state)])
                      ((or (not state) (fx>= i (vector-length x))) state))
                  state))]
          [(char-type? t) (and (char? x) state)]
          [(string-type? t) (and (string? x) state)]
          [(fxvector-type? t)
            (and
              (fxvector? x)
              (fx<= (fxvector-type-size-lower-bound t) (fxvector-length x))
              (or (unbound? (fxvector-type-size-upper-bound t))
                  (fx<= (fxvector-length x) (fxvector-type-size-upper-bound t)))
              state)]
          [(flvector-type? t)
            (and
              (flvector? x)
              (fx<= (flvector-type-size-lower-bound t) (flvector-length x))
              (or (unbound? (flvector-type-size-upper-bound t))
                  (fx<= (flvector-length x) (flvector-type-size-upper-bound t)))
              state)]
          [(bytevector-type? t)
            (and
              (bytevector? x)
              (fx<= (bytevector-type-size-lower-bound t) (bytevector-length x))
              (or (unbound? (bytevector-type-size-upper-bound t))
                  (fx<= (bytevector-length x) (bytevector-type-size-upper-bound t)))
              state)]
          [(union-type? t)
            (or (exists (lambda (t) (default-type-predicate t x state)) (union-type-alternatives t))
                (exists (lambda (t) (and (equal? t x) state)) (union-type-items t)))]
          [else (assertion-violationf 'default-type-predicate "unknown type ~s" t)])))
