#!chezscheme

(library (hash-map)
  (export (rename [make-hash-map hash-map])
          hash-map->alist
          hash-map-for-each
          hash-map?
          hash-map-size
          hash-map-insert
          hash-map-delete
          hash-map-lookup
          hash-map-hash)

  (import (chezscheme)
          (dbg))

  (define (hash-map-for-each hm f)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-for-each "expected (hash-map? hm) but got ~s" hm))
                  (unless (procedure? f) (assertion-violationf 'hash-map-for-each "expected (procedure? f) but got ~s" f))
                  (unless (= (procedure-arity-mask f) #b100) (assertion-violationf 'hash-map-for-each "expected (= (procedure-arity-mask f) #b100) but got ~a" (parameterize ([print-radix 2]) (format #f "~s" (procedure-arity-mask f)))))])
    (let loop ([content (hash-map-content hm)])
      (cond [(leaf? content) (f (leaf-key content) (leaf-value content))]
            [(branch? content) (vector-for-each loop (branch-items content))])))

  (define (hash? x) (and (number? x) (exact? x) (positive? x)))

  (define-record-type leaf
    [fields key-hash key value hash]
    [protocol (lambda (new)
                (lambda (key value)
                  (let ([key-hash (equal-hash key)])
                    (new key-hash key value (equal-hash (cons key-hash value))))))])

  (define-syntax branch-factor (identifier-syntax 4))
  (define-syntax branch-index-mask (identifier-syntax #b11))

  (define (branch-index depth hash)
    (meta-cond
      [(fx= (debug-level) 3)
        (assert (fixnum? depth))
        (assert (fxnonnegative? depth))
        (assert (hash? hash))
        (let ([result (bitwise-and branch-index-mask (bitwise-arithmetic-shift-right hash depth))])
          (assert (<= 0 result (sub1 branch-factor)))
          result)]
      [else (bitwise-and branch-index-mask (bitwise-arithmetic-shift-right hash depth))]))

  (define-record-type branch
    [fields size length depth items hash]
    [protocol (lambda (new)
                (lambda (depth items)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (fixnum? depth))
                                (assert (fxnonnegative? depth))
                                (assert (vector? items))
                                (assert (fx= (vector-length items) branch-factor))
                                (do  ([i 0 (fx1+ i)]
                                      [n-leaves 0 (if (leaf? (vector-ref items i)) (fx1+ n-leaves) n-leaves)]
                                      [n-branches 0 (if (branch? (vector-ref items i)) (fx1+ n-branches) n-branches)])
                                    ((fx= i branch-factor)
                                      (when (fxzero? n-branches)
                                        (assert (fx>= n-leaves 2)))
                                      (assert (fx>= (fx+ n-branches n-leaves) 1)))
                                  (let ([item (vector-ref items i)])
                                    (cond [(leaf? item) (assert (fx= i (branch-index depth (leaf-key-hash item))))]
                                          [(branch? item) (assert (fx= depth (fx1- (branch-depth item))))]
                                          [else (assert (not item))])))])
                  (do ([i 0 (fx1+ i)] [size/length (cons 0 0)
                                        (let ([item (vector-ref items i)])
                                          (cond [(leaf? item) (cons (fx1+ (car size/length)) (fx1+ (cdr size/length)))]
                                                [(branch? item) (cons (fx+ (branch-size item) (car size/length)) (fx1+ (cdr size/length)))]
                                                [else size/length]))])
                      ((fx= i branch-factor)
                        (meta-cond [(fx= (debug-level) 3) (assert (fxpositive? (cdr size/length)))])
                        (new (car size/length) (cdr size/length) depth items (equal-hash items))))))])

  (define (make-hash-map . alist-k/v)
    (fold-left
      (lambda (hm k/v)
        (meta-cond [(zero? (optimize-level)) (unless (pair? k/v) (assertion-violationf 'hash-map "expected (pair? k/v) but got ~s" k/v))])
        (hash-map-insert hm k/v))
      (internal-make-hash-map)
      alist-k/v))

  (define-record-type (hash-map internal-make-hash-map hash-map?)
    [fields size content hash]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 #f (equal-hash #f))]
                  [(content)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (or (not content)
                                              (leaf? content)
                                              (branch? content)))])
                    (new
                      (cond [(leaf? content) 1]
                            [(branch? content) (branch-size content)]
                            [else 0])
                      content
                      (equal-hash content))]))])

  (define hash-map-insert
    (case-lambda
      [(hm)
        (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-insert "expected (hash-map? hm) but got ~s" hm))])
        hm]
      [(hm k0/v0 k1/v1 . alist-k/v)
        (apply hash-map-insert (hash-map-insert hm k0/v0) k1/v1 alist-k/v)]
      [(hm k/v)
        (meta-cond [(zero? (optimize-level))
                      (unless (hash-map? hm) (assertion-violationf 'hash-map-insert "expected (hash-map? hm) but got ~s" hm))
                      (unless (pair? k/v) (assertion-violationf 'hash-map-insert "expected (pair? k/v) but got ~s" k/v))])
        (let ([result
                (internal-make-hash-map
                  (let loop  ([content (hash-map-content hm)]
                              [leaf (make-leaf (car k/v) (cdr k/v))]
                              [depth 0])
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (or (not content) (leaf? content) (branch? content)))
                                  (assert (fxnonnegative? depth))
                                  (assert (leaf? leaf))])
                    (cond [(branch? content)
                            (let ([i (branch-index depth (leaf-key-hash leaf))])
                              (make-branch depth
                                (vector-set/copy
                                  (branch-items content)
                                  i
                                  (loop (vector-ref (branch-items content) i) leaf (fx1+ depth)))))]
                          [(leaf? content)
                            (if (= (leaf-key-hash content) (leaf-key-hash leaf))
                                leaf
                                (let ([i-0 (branch-index depth (leaf-key-hash content))]
                                      [i-1 (branch-index depth (leaf-key-hash leaf))])
                                  (if (fx= i-0 i-1)
                                      (let ([items (make-vector branch-factor #f)])
                                        (vector-set! items i-0 (loop content leaf (fx1+ depth)))
                                        (make-branch depth items))
                                      (let ([items (make-vector branch-factor #f)])
                                        (vector-set! items i-0 content)
                                        (vector-set! items i-1 leaf)
                                        (make-branch depth items)))))]
                          [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                leaf])))])
          (meta-cond [(fx= (debug-level) 3)
                        (assert (hash-map? result))
                        (assert (fx>= (hash-map-size result) (hash-map-size hm)))])
          result)]))

  (define (hash-map->alist hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map->alist "expected (hash-map? hm) but got ~s" hm))])
    (let loop ([content (hash-map-content hm)] [acc '()])
      (cond [(leaf? content) (cons (cons (leaf-key content) (leaf-value content)) acc)]
            [(branch? content)
              (do ([i 0 (fx1+ i)] [acc acc (loop (vector-ref (branch-items content) i) acc)])
                  ((fx= i branch-factor) acc))]
            [else acc])))

  (define (hash-map-delete hm k)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-delete "expected (hash-map? hm) but got ~s" hm))])
    (call/1cc
      (lambda (return)
        (let ([k-hash (equal-hash k)])
          (let ([result
                  (internal-make-hash-map
                    (let loop ([content (hash-map-content hm)] [depth 0])
                      (meta-cond [(fx= (debug-level) 3)
                                    (assert (or (not content) (leaf? content) (branch? content)))
                                    (assert (fxnonnegative? depth))])
                      (cond [(branch? content)
                              (meta-cond [(fx= (debug-level) 3) (assert (fx= (branch-depth content) depth))])
                              (let ([i (branch-index depth k-hash)])
                                (cond [(vector-ref (branch-items content) i) =>
                                        (lambda (old-item)
                                          (let ([new-item (loop old-item (fx1+ depth))])
                                            (case (branch-length content)
                                              [1  (meta-cond [(fx= (debug-level) 3)
                                                                (assert (branch? old-item))
                                                                (assert (fx>= (branch-size old-item) 2))])
                                                  (if (leaf? new-item)
                                                      new-item
                                                      (begin
                                                        (meta-cond [(fx= (debug-level) 3) (assert (branch? new-item))])
                                                        (make-branch depth (vector-set/copy (branch-items content) i new-item))))]
                                              [2  (if new-item
                                                      (make-branch depth (vector-set/copy (branch-items content) i new-item))
                                                      (do ([j 0 (fx1+ j)])
                                                          ((and (not (fx= i j)) (vector-ref (branch-items content) j))
                                                            (meta-cond [(fx= (debug-level) 3) (assert (not new-item))])
                                                            (if (leaf? (vector-ref (branch-items content) j))
                                                                (vector-ref (branch-items content) j)
                                                                (make-branch depth (vector-set/copy (branch-items content) i new-item))))))]
                                              [else (make-branch depth (vector-set/copy (branch-items content) i new-item))])))]
                                      [else (return hm)]))]
                            [(leaf? content)
                              (if (= (leaf-key-hash content) k-hash)
                                  #f
                                  (return hm))]
                            [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                  (return hm)])))])
            (meta-cond [(fx= (debug-level) 3)
                          (assert (hash-map? result))
                          (assert (fx<= (hash-map-size result) (hash-map-size result)))])
            result)))))

  (define (hash-map-lookup hm k)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-lookup "expected (hash-map? hm) but got ~s" hm))])
    (let ([k-hash (equal-hash k)])
      (meta-cond [(fx= (debug-level) 3) (assert (hash? k-hash))])
      (let ([result
              (let loop  ([content (hash-map-content hm)]
                          [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? content)))
                              (assert (fxnonnegative? depth))])
                (cond [(branch? content)
                        (meta-cond [(fx= (debug-level) 3) (assert (fx= depth (branch-depth content)))])
                        (loop (vector-ref (branch-items content) (branch-index depth k-hash)) (fx1+ depth))]
                      [(leaf? content) (and (= k-hash (leaf-key-hash content)) `[,k . ,(leaf-value content)])]
                      [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                            #f]))])
        (meta-cond [(fx= (debug-level) 3) (assert (or (not result) (pair? result)))])
        result)))

  (meta-cond
    [(fx= (debug-level) 3)
      (record-writer (record-type-descriptor hash-map)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "#[hash-map ")
          (wr (hash-map-size r) textual-output-port)
          (put-char textual-output-port #\])))]
    [else
      (record-writer (record-type-descriptor leaf)
        (lambda (r textual-output-port wr)
          (put-char textual-output-port #\()
          (wr (leaf-key r) textual-output-port)
          (put-char textual-output-port #\space)
          (wr (leaf-value r) textual-output-port)
          (put-char textual-output-port #\))))

      (record-writer (record-type-descriptor branch)
        (lambda (r textual-output-port wr)
          (vector-for-each
            (lambda (item)
              (when item
                (when (leaf? item) (put-char textual-output-port #\space))
                (wr item textual-output-port)))
            (branch-items r))))

      (record-writer (record-type-descriptor hash-map)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "#[hash-map")
          (cond [(branch? (hash-map-content r))
                  (wr (hash-map-content r) textual-output-port)]
                [(leaf? (hash-map-content r))
                  (put-char textual-output-port #\space)
                  (wr (hash-map-content r) textual-output-port)])
          (put-char textual-output-port #\])))])

  (record-type-hash-procedure (record-type-descriptor leaf)
    (lambda (r #:hash) (leaf-hash r)))

  (record-type-hash-procedure (record-type-descriptor branch)
    (lambda (r #:hash) (branch-hash r)))

  (record-type-hash-procedure (record-type-descriptor hash-map)
    (lambda (r #:hash) (hash-map-hash r)))

  (record-type-equal-procedure (record-type-descriptor hash-map)
    (lambda (a b e?)
      (and (e? (hash-map-size a) (hash-map-size b))
        (let loop ([a (hash-map-content a)] [b (hash-map-content b)])
          (cond [(eq? a b)]
                [(and (leaf? a) (leaf? b))
                  (and
                    (e? (leaf-key a) (leaf-key b))
                    (e? (leaf-value a) (leaf-value b)))]
                [else (and (branch? a) (branch? b)
                        (e? (branch-size a) (branch-size b))
                        (do ([i 0 (fx1+ i)] [x? #t
                                                (and x? (loop (vector-ref (branch-items a) i)
                                                              (vector-ref (branch-items b) i)))])
                            ((or (not x?) (fx= i branch-factor)) x?)))]))))))
