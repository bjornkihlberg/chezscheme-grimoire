#!chezscheme

(library (hash-set)
  (export list->hash-set
          vector->hash-set
          hash-set->list
          hash-set->vector
          hash-set?
          hash-set-size
          hash-set-insert
          hash-set-contains?
          hash-set-hash
          hash-set-empty?
          hash-set-empty)

  (import (chezscheme)
          (dbg))

  (define-syntax branch-factor (identifier-syntax 4))

  (define-syntax branch-index-mask (identifier-syntax #b11))

  (define (hash? x) (and (number? x) (exact? x) (positive? x)))

  (define-record-type leaf
    [fields hash value]
    [protocol (lambda (new)
                (lambda (value)
                  (new (equal-hash (cons '#:leaf value)) value)))])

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
    [fields size length depth-index items hash]
    [protocol (lambda (new)
                (lambda (depth-index items)
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (fixnum? depth-index))
                                (assert (fxnonnegative? depth-index))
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
                                    (cond [(branch? item) (assert (fx= depth-index (fx1- (branch-depth-index item))))]
                                          [(leaf? item) (assert (fx= i (branch-index depth-index (equal-hash item))))]
                                          [else (assert (not item))])))])
                  (do ([i 0 (fx1+ i)] [size/length (cons 0 0)
                                        (let ([item (vector-ref items i)])
                                          (cond [(leaf? item) (cons (fx1+ (car size/length)) (fx1+ (cdr size/length)))]
                                                [(branch? item) (cons (fx+ (branch-size item) (car size/length)) (fx1+ (cdr size/length)))]
                                                [else size/length]))])
                      ((fx= i branch-factor)
                        (meta-cond [(fx= (debug-level) 3) (assert (fxpositive? (cdr size/length)))])
                        (new (car size/length) (cdr size/length) depth-index items (equal-hash items))))))])

  (define-record-type hash-set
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

  (define hash-set-empty (make-hash-set))

  (define (hash-set-empty? hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set-empty? "expected (hash-set? hs) but got ~s" hs))])
    (not (hash-set-content hs)))

  (define (hash-set-insert v hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set-insert "expected (hash-set? hs) but got ~s" hs))])
    (let ([result
            (make-hash-set
              (let loop ([content (hash-set-content hs)] [leaf (make-leaf v)] [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? content)))
                              (assert (fxnonnegative? depth))
                              (assert (leaf? leaf))])
                (cond [(branch? content)
                        (let ([i (branch-index depth (leaf-hash leaf))])
                          (make-branch depth
                            (vector-set/copy
                              (branch-items content)
                              i
                              (loop (vector-ref (branch-items content) i) leaf (fx1+ depth)))))]
                      [(leaf? content)
                        (if (= (leaf-hash content) (leaf-hash leaf))
                            leaf
                            (let ([i-0 (branch-index depth (leaf-hash content))]
                                  [i-1 (branch-index depth (leaf-hash leaf))])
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
                    (assert (hash-set? result))
                    (assert (fx>= (hash-set-size result) (hash-set-size hs)))])
      result))

  (define vector->hash-set
    (case-lambda
      [(vs) (vector->hash-set hash-set-empty vs)]
      [(hs vs)
        (meta-cond [(zero? (optimize-level))
                      (unless (hash-set? hs) (assertion-violationf 'vector->hash-set "expected (hash-set? hs) but got ~s" hs))
                      (unless (list? vs) (assertion-violationf 'vector->hash-set "expected (list? vs) but got ~s" vs))])
        (fold-left (lambda (acc v) (hash-set-insert v acc)) hs vs)]))

  (define list->hash-set
    (case-lambda
      [(vs) (list->hash-set hash-set-empty vs)]
      [(hs vs)
        (meta-cond [(zero? (optimize-level))
                      (unless (hash-set? hs) (assertion-violationf 'list->hash-set "expected (hash-set? hs) but got ~s" hs))
                      (unless (list? vs) (assertion-violationf 'list->hash-set "expected (list? vs) but got ~s" vs))])
        (fold-left (lambda (acc v) (hash-set-insert v acc)) hs vs)]))

  (define (hash-set->vector hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set->vector "expected (hash-set? hs) but got ~s" hs))])
    (let loop ([content (hash-set-content hs)] [acc '()])
      (cond [(leaf? content) (cons (leaf-value content) acc)]
            [(branch? content)
              (do ([i 0 (fx1+ i)] [acc acc (loop (vector-ref (branch-items content) i) acc)])
                  ((fx= i branch-factor) acc))]
            [else acc])))

  (define (hash-set->list hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set->list "expected (hash-set? hs) but got ~s" hs))])
    (let loop ([content (hash-set-content hs)] [acc '()])
      (cond [(leaf? content) (cons (leaf-value content) acc)]
            [(branch? content)
              (do ([i 0 (fx1+ i)] [acc acc (loop (vector-ref (branch-items content) i) acc)])
                  ((fx= i branch-factor) acc))]
            [else acc])))

  (define (hash-set-delete v hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set-delete "expected (hash-set? hs) but got ~s" hs))])
    (let ([v-hash (equal-hash v)])
      (let ([result
              (make-hash-set
                (let loop ([content (hash-set-content hs)] [depth 0])
                  (meta-cond [(fx= (debug-level) 3)
                                (assert (or (not content) (leaf? content) (branch? content)))
                                (assert (fxnonnegative? depth))])
                  (cond [(branch? content)
                          (meta-cond [(fx= (debug-level) 3) (assert (fx= (branch-depth-index content) depth))])
                          (let ([i (branch-index depth v-hash)])
                            (cond [(vector-ref (branch-items content) i) =>
                                    (lambda (old-item)
                                      (let ([new-item (loop old-item (fx1+ depth))])
                                        (if (eq? new-item old-item)
                                            content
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
                                              [else (make-branch depth (vector-set/copy (branch-items content) i new-item))]))))]
                                  [else content]))]
                        [(leaf? content)
                          (if (= (leaf-hash content) v-hash)
                              #f
                              content)]
                        [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                              content])))])
        (meta-cond [(fx= (debug-level) 3)
                      (assert (hash-set? result))
                      (assert (fx<= (hash-set-size result) (hash-set-size result)))])
        result)))

  (define (hash-set-contains? v hs)
    (meta-cond [(zero? (optimize-level)) (unless (hash-set? hs) (assertion-violationf 'hash-set-contains? "expected (hash-set? hs) but got ~s" hs))])
    (let ([v-hash (equal-hash v)])
      (meta-cond [(fx= (debug-level) 3) (assert (hash? v-hash))])
      (let ([result
              (let loop  ([content (hash-set-content hs)]
                          [depth 0])
                (meta-cond [(fx= (debug-level) 3)
                              (assert (or (not content) (leaf? content) (branch? content)))
                              (assert (fxnonnegative? depth))])
                (cond [(branch? content)
                        (meta-cond [(fx= (debug-level) 3) (assert (fx= depth (branch-depth-index content)))])
                        (loop (vector-ref (branch-items content) (branch-index depth v-hash)) (fx1+ depth))]
                      [(leaf? content) (= v-hash (leaf-hash content))]
                      [else (meta-cond [(fx= (debug-level) 3) (assert (not content))])
                            #f]))])
        (meta-cond [(fx= (debug-level) 3) (assert (or (not result) (pair? result)))])
        result)))

  (meta-cond
    [(fx= (debug-level) 3)
      (record-writer (record-type-descriptor hash-set)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "#[hash-set ")
          (wr (hash-set-size r) textual-output-port)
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

      (record-writer (record-type-descriptor hash-set)
        (lambda (r textual-output-port wr)
          (put-string textual-output-port "#[hash-set")
          (cond [(branch? (hash-set-content r))
                  (wr (hash-set-content r) textual-output-port)]
                [(leaf? (hash-set-content r))
                  (put-char textual-output-port #\space)
                  (wr (hash-set-content r) textual-output-port)])
          (put-char textual-output-port #\])))])

  (record-type-hash-procedure (record-type-descriptor leaf)
    (lambda (r #:hash) (leaf-hash r)))

  (record-type-hash-procedure (record-type-descriptor branch)
    (lambda (r #:hash) (branch-hash r)))

  (record-type-hash-procedure (record-type-descriptor hash-set)
    (lambda (r #:hash) (hash-set-hash r)))

  (record-type-equal-procedure (record-type-descriptor hash-set)
    (lambda (a b e?)
      (and (e? (hash-set-size a) (hash-set-size b))
        (let loop ([a (hash-set-content a)] [b (hash-set-content b)])
          (cond [(eq? a b)]
                [(and (leaf? a) (leaf? b)) (e? (leaf-value a) (leaf-value b))]
                [else (and (branch? a) (branch? b)
                        (e? (branch-size a) (branch-size b))
                        (do ([i 0 (fx1+ i)] [x? #t
                                                (and x? (loop (vector-ref (branch-items a) i)
                                                              (vector-ref (branch-items b) i)))])
                            ((or (not x?) (fx= i branch-factor)) x?)))]))))))
