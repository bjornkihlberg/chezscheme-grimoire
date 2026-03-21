#!chezscheme

(library (hash-map)
  (export internal-hash-procedure
          hash-map?
          hash-map-size
          hash-map-insert
          hash-map-delete
          hash-map-lookup
          hash-map-empty?
          hash-map-empty)

  (import (chezscheme)
          (dbg))

  (define internal-hash-procedure
    (make-parameter
      equal-hash
      (lambda (internal-hash-procedure)
        (assert (procedure? internal-hash-procedure))
        (assert (logbit? 1 (procedure-arity-mask internal-hash-procedure)))
        internal-hash-procedure)))

  (define-record-type leaf
    [fields hash key value]
    [protocol (lambda (new)
                (lambda (hash key value)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (fixnum? hash))
                                (assert (fxpositive? hash))
                                (assert (fx= hash ((internal-hash-procedure) key)))])
                  (new hash key value)))])

  (define-syntax branch-factor (identifier-syntax 4))
  (define-syntax branch-index-mask (identifier-syntax 3))

  (define-record-type branch
    [fields size depth items]
    [protocol (lambda (new)
                (lambda (depth items)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (fixnum? depth))
                                (assert (fxnonnegative? depth))
                                (assert (vector? items))
                                (assert (fx= (vector-length items) branch-factor))
                                (do ([i 0 (fx1+ i)] [found-item? #f (if found-item? #t (and (vector-ref items i) #t))])
                                    ((fx= i branch-factor)
                                      (assert found-item?))
                                  (let ([item (vector-ref items i)])
                                    (cond [(leaf? item) (assert (fx= i (fxand branch-index-mask (fxarithmetic-shift-right (leaf-hash item) depth))))]
                                          [(branch? item) (assert (fx= depth (fx1+ (branch-depth item))))]
                                          [else (assert (not item))])))])
                  (do ([i 0 (fx1+ i)] [size 0 (let ([item (vector-ref items i)])
                                                (cond [(leaf? item) (fx1+ size 1)]
                                                      [(branch? item) (fx+ (branch-size item) size)]
                                                      [else size]))])
                      ((fx= i branch-factor)
                        (new size depth items)))))])

  (define-record-type hash-map
    [fields size content]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 #f)]
                  [(content)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (or (leaf? content)
                                              (branch? content)))])
                    (new
                      (if (leaf? content) 1 (branch-size content))
                      content)]))])

  (define hash-map-empty (make-hash-map))

  (define (hash-map-empty? hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-empty? "expected (hash-map? hm) but got ~s" hm))])
    (not (hash-map-content hm)))

  (define (hash-map-insert hm k/v . alist-k/v)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-insert "expected (hash-map? hm) but got ~s" hm))
                  (for-each (lambda (k/v) (unless (pair? k/v) (assertion-violationf 'hash-map-insert "expected (pair? k/v) but got ~s" k/v)))
                            (cons k/v alist-k/v))
                  (do ([alist-k/v (cons k/v alist-k/v) (cdr alist-k/v)])
                      ((null? alist-k/v))
                    (unless (not (assoc (caar alist-k/v) (cdr alist-k/v))) (assertion-violationf 'hash-map-insert "expected unique keys but got ~s" (caar alist-k/v))))])
    (let-syntax ([hash (syntax-rules () [(_ x) (fx= (debug-level) 3) ((internal-hash-procedure) x)]
                                        [(_ x) (equal-hash x)])])
      (let ([result
              (make-hash-map
                (let loop  ([content (hash-map-content hm)]
                            [n/leaves (do ([alist-k/v (cons k/v alist-k/v) (cdr alist-k/v)] [n 0 (fx1+ n)] [leaves '() (cons (make-leaf (hash (caar alist-k/v)) (caar alist-k/v) (cdar alist-k/v)) leaves)])
                                          ((null? alist-k/v) (cons n leaves)))]
                            [depth 0])
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (or (not content) (leaf? content) (branch? hm)))
                                (assert (fxnonnegative? depth))
                                (assert (fixnum? (car n/leaves)))
                                (assert (fxpositive? (car n/leaves)))
                                (assert (fx= (car n/leaves) (length (cdr n/leaves))))
                                (for-each (lambda (leaf) (assert (leaf? leaf)))
                                          (cdr n/leaves))])
                  (let ([n-leaves (car n/leaves)] [leaves (cdr n/leaves)])
                    (cond [(branch? content) todo]
                          [(leaf? content) todo]
                          [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                (if (fx> n-leaves 1)
                                    todo
                                    (car leaves))]))))])
        (meta-cond [(fx= (debug-level) 3)
                      (assert (hash-map? result))
                      (assert (fx>= (hash-map-size result) (hash-map-size hm)))])
        result)))

  (define (hash-map-delete hm . ks)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-delete "expected (hash-map? hm) but got ~s" hm))
                  (do ([ks ks (cdr ks)])
                      ((null? ks))
                    (unless (not (member (car ks) (cdr ks))) (assertion-violationf 'hash-map-delete "expected unique keys but got ~s" (car ks))))])
    (let ([result
            todo])
      (meta-cond [(fx= (debug-level) 3)
                    (assert (hash-map? result))
                    (assert (fx<= (hash-map-size result) (hash-map-size hm)))])
      result))

  (define (hash-map-lookup k hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-lookup "expected (hash-map? hm) but got ~s" hm))])
    (let ([k-hash (meta-cond [(fx= (debug-level) 3) ((internal-hash-procedure) k)] [else (equal-hash k)])])
      (let ([result
              (let loop  ([content (hash-map-content hm)]
                          [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? hm)))
                              (assert (fxnonnegative? depth))])
                (cond [(branch? content) todo]
                      [(leaf? content)
                        (if (fx= k-hash (leaf-hash content))
                            (cons (leaf-key content) (leaf-value content))
                            #f)]
                      [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                            todo]))])
        (meta-cond [(fx= (debug-level) 3) (assert (or (not result) (pair? result)))])
        result))))
