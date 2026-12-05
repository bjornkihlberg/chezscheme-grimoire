#!chezscheme

(library (hash-map)
  (export (rename [make-hash-map hash-map])
          hash-map->alist
          hash-map-for-each
          hash-map-for-all
          hash-map-exists
          hash-map-fold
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
      (cond [(leaf? content) (for-each (lambda (key/value) (f (car key/value) (cdr key/value))) (leaf-alist-key/value content))]
            [(branch? content) (vector-for-each loop (branch-items content))])))

  (define (hash-map-for-all hm f)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-for-all "expected (hash-map? hm) but got ~s" hm))
                  (unless (procedure? f) (assertion-violationf 'hash-map-for-all "expected (procedure? f) but got ~s" f))
                  (unless (logbit? 2 (procedure-arity-mask f)) (assertion-violation 'hash-map-for-all "expected (logbit? 2 (procedure-arity-mask f))"))])
    (call/1cc
      (lambda (return)
        (let loop ([content (hash-map-content hm)])
          (cond [(leaf? content) (unless (for-all (lambda (key/value) (f (car key/value) (cdr key/value))) (leaf-alist-key/value content)) (return #f))]
                [(branch? content) (vector-for-each loop (branch-items content))]))
        #t)))

  (define (hash-map-exists hm f)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-exists "expected (hash-map? hm) but got ~s" hm))
                  (unless (procedure? f) (assertion-violationf 'hash-map-exists "expected (procedure? f) but got ~s" f))
                  (unless (logbit? 2 (procedure-arity-mask f)) (assertion-violation 'hash-map-exists "expected (logbit? 2 (procedure-arity-mask f))"))])
    (call/1cc
      (lambda (return)
        (let loop ([content (hash-map-content hm)])
          (cond [(leaf? content) (cond [(exists (lambda (key/value) (f (car key/value) (cdr key/value))) (leaf-alist-key/value content)) => return])]
                [(branch? content) (vector-for-each loop (branch-items content))]))
        #f)))

  (define (hash-map-fold hm acc f)
    (meta-cond [(zero? (optimize-level))
                  (unless (hash-map? hm) (assertion-violationf 'hash-map-fold "expected (hash-map? hm) but got ~s" hm))
                  (unless (procedure? f) (assertion-violationf 'hash-map-fold "expected (procedure? f) but got ~s" f))
                  (unless (logbit? 3 (procedure-arity-mask f)) (assertion-violation 'hash-map-fold "expected (logbit? 3 (procedure-arity-mask f))"))])
    (let loop ([content (hash-map-content hm)] [acc acc])
        (cond [(leaf? content) (fold-left (lambda (acc key/value) (f acc (car key/value) (cdr key/value))) acc (leaf-alist-key/value content))]
              [(branch? content)
                (do ([i 0 (fx1+ i)] [acc acc (loop (vector-ref (branch-items content) i) acc)])
                    ((fx>= i branch-factor) acc))]
              [else acc])))

  (define (hash? x) (and (number? x) (exact? x) (positive? x)))

  (define-record-type leaf
    [fields size key-hash alist-key/value hash]
    [protocol (lambda (new)
                (lambda (alist-key/value)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (list? alist-key/value))
                                (assert (pair? alist-key/value))
                                (assert (pair? (car alist-key/value)))
                                (for-each (lambda (key/value)
                                            (assert (pair? key/value))
                                            (assert (= (equal-hash (caar alist-key/value)) (equal-hash (car key/value)))))
                                          (cdr alist-key/value))
                                (let loop ([alist-key/value alist-key/value] [vh0 (equal-hash (cdar alist-key/value))])
                                  (unless (null? alist-key/value)
                                    (let ([vh1 (equal-hash (cdar alist-key/value))])
                                      (assert (>= vh1 vh0))
                                      (assert (not (assoc (caar alist-key/value) (cdr alist-key/value))))
                                      (loop (cdr alist-key/value) vh1))))])
                  (new
                    (length alist-key/value)
                    (equal-hash (caar alist-key/value))
                    alist-key/value
                    (equal-hash alist-key/value))))])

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
                                      [n-leaves 0 (if (leaf? (vector-ref items i)) (fx+ (leaf-size (vector-ref items i)) n-leaves) n-leaves)]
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
                                          (cond [(leaf? item) (cons (fx+ (leaf-size item) (car size/length)) (fx1+ (cdr size/length)))]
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
                      (cond [(leaf? content) (leaf-size content)]
                            [(branch? content) (branch-size content)]
                            [else 0])
                      content
                      (equal-hash content))]))])

  (define (insert-k/v-sorted k/v items)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (pair? k/v))
                  (assert (list? items))
                  (for-each (lambda (item) (assert (pair? item))) items)])
    (if (null? items)
        (list k/v)
        (let ([v-hash (equal-hash (cdr k/v))])
          (let loop ([prev '()] [items items])
            (if (null? items)
                (fold-left (lambda (acc x) (cons x acc)) (list k/v) prev)
                (if (>= (equal-hash (cdar items)) v-hash)
                    (fold-left (lambda (acc x) (cons x acc)) (cons k/v items) prev)
                    (loop (cons (car items) prev) (cdr items))))))))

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
        (call/1cc
          (lambda (return)
            (let ([result
                    (internal-make-hash-map
                      (let ([k-hash (equal-hash (car k/v))])
                        (let loop ([content (hash-map-content hm)] [depth 0])
                          (meta-cond [(fx= (debug-level) 3)
                                        (assert (or (not content) (leaf? content) (branch? content)))
                                        (assert (fxnonnegative? depth))])
                          (cond [(branch? content)
                                  (let ([i (branch-index depth k-hash)])
                                    (make-branch depth
                                      (vector-set/copy
                                        (branch-items content)
                                        i
                                        (loop (vector-ref (branch-items content) i) (fx1+ depth)))))]
                                [(leaf? content)
                                  (if (= (leaf-key-hash content) k-hash)
                                      (let loop ([prev-items '()] [next-items (leaf-alist-key/value content)])
                                        (cond [(null? next-items) (make-leaf (insert-k/v-sorted k/v (leaf-alist-key/value content)))]
                                              [(equal? (caar next-items) (car k/v))
                                                (if (equal? (cdar next-items) (cdr k/v))
                                                    (return hm)
                                                    (make-leaf (insert-k/v-sorted k/v (fold-left (lambda (next-items prev-item) (cons prev-item next-items)) (cdr next-items) prev-items))))]
                                              [else (loop (cons (car next-items) prev-items) (cdr next-items))]))
                                      (let ([i-0 (branch-index depth (leaf-key-hash content))]
                                            [i-1 (branch-index depth k-hash)])
                                        (if (fx= i-0 i-1)
                                            (let ([items (make-vector branch-factor #f)])
                                              (vector-set! items i-0 (loop content (fx1+ depth)))
                                              (make-branch depth items))
                                            (let ([items (make-vector branch-factor #f)])
                                              (vector-set! items i-0 content)
                                              (vector-set! items i-1 (make-leaf (list k/v)))
                                              (make-branch depth items)))))]
                                [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                      (make-leaf (list k/v))]))))])
              (meta-cond [(fx= (debug-level) 3)
                            (assert (hash-map? result))
                            (assert (fx>= (hash-map-size result) (hash-map-size hm)))])
              result)))]))

  (define (hash-map->alist hm)
    (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map->alist "expected (hash-map? hm) but got ~s" hm))])
    (let loop ([content (hash-map-content hm)] [acc '()])
      (cond [(leaf? content) (fold-left (lambda (acc key/value) (cons key/value acc)) acc (leaf-alist-key/value content))]
            [(branch? content)
              (do ([i 0 (fx1+ i)] [acc acc (loop (vector-ref (branch-items content) i) acc)])
                  ((fx= i branch-factor) acc))]
            [else acc])))

  (define hash-map-delete
    (case-lambda
      [(hm)
        (meta-cond [(zero? (optimize-level)) (unless (hash-map? hm) (assertion-violationf 'hash-map-delete "expected (hash-map? hm) but got ~s" hm))])
        hm]
      [(hm k0 k1 . ks)
        (apply hash-map-delete (hash-map-delete hm k0) k1 ks)]
      [(hm k)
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
                                      (let loop ([items (leaf-alist-key/value content)] [xs '()])
                                        (if (null? items)
                                            (return hm)
                                            (if (equal? (caar items) k)
                                                (if (and (null? xs) (null? (cdr items)))
                                                    #f
                                                    (make-leaf (fold-left (lambda (items x) (cons x items)) (cdr items) xs)))
                                                (loop (cdr items) (cons (car items) xs))))
                                        #; #f)
                                      (return hm))]
                                [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                      (return hm)])))])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (hash-map? result))
                              (assert (fx<= (hash-map-size result) (hash-map-size result)))])
                result))))]))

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
                      [(leaf? content) (and (= k-hash (leaf-key-hash content)) (assoc k (leaf-alist-key/value content)))]
                      [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                            #f]))])
        (meta-cond [(fx= (debug-level) 3) (assert (or (not result) (pair? result)))])
        result)))

    (record-writer (record-type-descriptor leaf)
      (lambda (r textual-output-port wr)
        (put-char textual-output-port #\()
        (wr (caar (leaf-alist-key/value r)) textual-output-port)
        (put-char textual-output-port #\space)
        (wr (cdar (leaf-alist-key/value r)) textual-output-port)
        (put-char textual-output-port #\))
        (for-each (lambda (key/value)
                    (put-string textual-output-port " (")
                    (wr (car key/value) textual-output-port)
                    (put-char textual-output-port #\space)
                    (wr (cdr key/value) textual-output-port)
                    (put-char textual-output-port #\)))
                  (cdr (leaf-alist-key/value r)))))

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
        (put-char textual-output-port #\])))

  (record-type-hash-procedure (record-type-descriptor leaf)
    (lambda (r #:hash) (leaf-hash r)))

  (record-type-hash-procedure (record-type-descriptor branch)
    (lambda (r #:hash) (branch-hash r)))

  (record-type-hash-procedure (record-type-descriptor hash-map)
    (lambda (r #:hash) (hash-map-hash r)))

  (record-type-equal-procedure (record-type-descriptor leaf)
    (lambda (a b e?) (and (= (leaf-hash a) (leaf-hash b))
                          (= (leaf-size a) (leaf-size b))
                          (for-all
                            (lambda (a-key/value)
                              (exists (lambda (b-key/value) (e? a-key/value b-key/value))
                                      (leaf-alist-key/value b)))
                            (leaf-alist-key/value a)))))

  (record-type-equal-procedure (record-type-descriptor branch)
    (lambda (a b e?) (and (= (branch-hash a) (branch-hash b))
                          (e? (branch-items a) (branch-items b)))))

  (record-type-equal-procedure (record-type-descriptor hash-map)
    (lambda (a b e?) (and (= (hash-map-hash a) (hash-map-hash b))
                          (e? (hash-map-content a) (hash-map-content b))))))
