#!chezscheme

(library (hash-map)
  (export internal-hash-procedure
          hash-map?
          hash-map-size
          hash-map-insert
          hash-map-delete
          hash-map-lookup
          hash-map-hash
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

  (define (hash? x) (and (number? x) (exact? x) (positive? x)))

  (define-record-type leaf
    [fields key-hash key value hash]
    [protocol (lambda (new)
                (lambda (key value)
                  (meta-cond
                    [(fx= (debug-level) 3)
                      (let ([key-hash ((internal-hash-procedure) key)])
                        (assert (hash? key-hash))
                        (new key-hash key value (equal-hash (cons key-hash value))))]
                    [else
                      (let ([key-hash (equal-hash key)])
                        (new key-hash key value (equal-hash (cons key-hash value))))])))])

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
    [fields size depth items hash]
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
                                    (cond [(leaf? item) (assert (fx= i (branch-index depth (leaf-key-hash item))))]
                                          [(branch? item) (assert (fx= depth (fx1- (branch-depth item))))]
                                          [else (assert (not item))])))])
                  (do ([i 0 (fx1+ i)] [size 0 (let ([item (vector-ref items i)])
                                                (cond [(leaf? item) (fx1+ size)]
                                                      [(branch? item) (fx+ (branch-size item) size)]
                                                      [else size]))])
                      ((fx= i branch-factor)
                        (new size depth items (equal-hash items))))))])

  (define-record-type hash-map
    [fields size content hash]
    [protocol (lambda (new)
                (case-lambda
                  [() (new 0 #f (equal-hash #f))]
                  [(content)
                    (meta-cond [(fx= (debug-level) 3)
                                  (assert (or (leaf? content)
                                              (branch? content)))])
                    (new
                      (if (leaf? content) 1 (branch-size content))
                      content
                      (equal-hash content))]))])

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
    (let ([result
            (make-hash-map
              (let loop  ([content (hash-map-content hm)]
                          [leaves (do ([alist-k/v (cons k/v alist-k/v) (cdr alist-k/v)] [leaves '() (cons (make-leaf (caar alist-k/v) (cdar alist-k/v)) leaves)])
                                      ((null? alist-k/v) leaves))]
                          [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? content)))
                              (assert (fxnonnegative? depth))
                              (assert (list? leaves))
                              (assert (pair? leaves))
                              (for-each (lambda (leaf) (assert (leaf? leaf)))
                                        leaves)])
                (if (pair? (cdr leaves))
                    (let ([items (make-vector branch-factor '())])
                      (for-each (lambda (leaf)
                                  (let ([i (branch-index depth (leaf-key-hash leaf))])
                                    (vector-set! items i (cons leaf (vector-ref items i)))))
                                leaves)
                      (cond [(branch? content)
                              (make-branch depth
                                (vector-map (lambda (content leaves)
                                              (if (null? leaves)
                                                  content
                                                  (loop content leaves (fx1+ depth))))
                                            (branch-items content) items))]
                            [(leaf? content)
                              (let ([i (branch-index depth (leaf-key-hash content))])
                                (vector-set! items i (cons content (vector-ref items i)))
                                (make-branch depth
                                  (vector-map (lambda (leaves)
                                                (if (null? leaves)
                                                    #f
                                                    (loop #f leaves (fx1+ depth))))
                                              items)))]
                            [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                  (make-branch depth
                                    (vector-map (lambda (leaves) (and (pair? leaves) (loop #f leaves (fx1+ depth))))
                                                items))]))
                    (cond [(branch? content)
                            (let ([i (branch-index depth (leaf-key-hash (car leaves)))])
                              (make-branch depth
                                (vector-set/copy
                                  (branch-items content)
                                  i
                                  (loop (vector-ref (branch-items content) i) leaves (fx1+ depth)))))]
                          [(leaf? content)
                            (let ([i-0 (branch-index depth (leaf-key-hash content))]
                                  [i-1 (branch-index depth (leaf-key-hash (car leaves)))])
                              (if (fx= i-0 i-1)
                                  (let ([items (make-vector branch-factor #f)])
                                    (vector-set! items i-0 (loop #f (cons content leaves) (fx1+ depth)))
                                    (make-branch depth items))
                                  (let ([items (make-vector branch-factor #f)])
                                    (vector-set! items i-0 content)
                                    (vector-set! items i-1 (car leaves))
                                    (make-branch depth items))))]
                          [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                                (car leaves)]))))])
      (meta-cond [(fx= (debug-level) 3)
                    (assert (hash-map? result))
                    (assert (fx>= (hash-map-size result) (hash-map-size hm)))])
      result))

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
      (meta-cond [(fx= (debug-level) 3) (assert (hash? k-hash))])
      (let ([result
              (let loop  ([content (hash-map-content hm)]
                          [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? content)))
                              (assert (fxnonnegative? depth))])
                (cond [(branch? content)
                        (meta-cond [(fx= (debug-level) 3) (assert (fx= depth (branch-depth content)))])
                        (let ([item (vector-ref (branch-items content) (branch-index depth k-hash))])
                          (cond [(branch? item) (loop item (fx1+ depth))]
                                [(leaf? item)
                                  (if (= k-hash (leaf-key-hash item))
                                      `[,k . ,(leaf-value item)]
                                      #f)]
                                [else (meta-cond [(fx= (debug-level) 3) (assert (not item))])
                                      #f]))]
                      [(leaf? content)
                        (if (= k-hash (leaf-key-hash content))
                            `[,k . ,(leaf-value content)]
                            #f)]
                      [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                            todo]))])
        (meta-cond [(fx= (debug-level) 3) (assert (or (not result) (pair? result)))])
        result)))

  (meta-cond
    [(fx= (debug-level) 3)
      (record-writer (record-type-descriptor leaf)
        (lambda (r textual-output-port wr)
          (put-char textual-output-port #\{)
          (wr (leaf-key r) textual-output-port)
          (put-string textual-output-port " : ")
          (wr (leaf-value r) textual-output-port)
          (put-char textual-output-port #\})))

      (record-writer (record-type-descriptor branch)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "{ ")
          (if (vector-ref (branch-items r) 0)
              (wr (vector-ref (branch-items r) 0) textual-output-port)
              (put-char textual-output-port #\_))
          (do ([i 1 (fx1+ i)])
              ((fx= i branch-factor))
            (put-char textual-output-port #\space)
            (if (vector-ref (branch-items r) i)
                (wr (vector-ref (branch-items r) i) textual-output-port)
                (put-char textual-output-port #\_)))
          (put-string textual-output-port " }")))

      (record-writer (record-type-descriptor hash-map)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "#[hash-map ")
          (wr (hash-map-content r) textual-output-port)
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
          (wr (hash-map-content r) textual-output-port)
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
                [(and (branch? a) (branch? b))
                  todo
                  (and
                    (e? (branch-size a) (branch-size b))
                    (do ([i 0 (fx1+ i)] [x? #t
                                            (and x? (loop (vector-ref (branch-items a) i)
                                                          (vector-ref (branch-items b) i)))])
                        ((or (not x?) (fx= i branch-factor)) x?)))]
                [else todo #f]))))))
