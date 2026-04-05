#!chezscheme

(library (propagator)
  (export make-cell
          cell?
          cell-state
          observe
          unbound?
          in!)

  (import (chezscheme)
          (hash-map)
          (hash-set)
          (only (amb)
            amb
            call/amb<-
            current-amb-generation
            on-backtrack!)
          (dbg))

  (define-syntax unbound (identifier-syntax '#:unbound))

  (define (unbound? x) (eq? x unbound))

  (define internal-counter (box 0))

  (define (get-internal-count)
    (let ([internal-count (unbox internal-counter)])
      (set-box! internal-counter (add1 internal-count))
      internal-count))

  (define-record-type cell
    [fields identifier
            internal-identifier
            (mutable generation)
            (mutable state)
            (mutable watchers)]
    [protocol (lambda (new)
                (lambda (identifier)
                  (meta-cond [(zero? (optimize-level)) (assert (symbol? identifier))])
                  (new
                    identifier
                    (get-internal-count)
                    (current-amb-generation)
                    unbound
                    (hash-map))))])

  (define (register-cell-amb-rewind! cell)
    (let ([cell-generation-0 (cell-generation cell)]
          [amb-generation-0  (current-amb-generation)])
      (when (< cell-generation-0 amb-generation-0)
        (let ([cell-state-0 (cell-state cell)]
              [cell-watchers-0 (cell-watchers cell)])
          (cell-generation-set! cell amb-generation-0)
          (on-backtrack!
            (lambda ()
              (cell-generation-set! cell cell-generation-0)
              (cell-state-set! cell cell-state-0)
              (cell-watchers-set! cell cell-watchers-0)))))))

  (define (in! cell item . items)
    (meta-cond [(zero? (optimize-level)) (unless (cell? cell) (assertion-violationf 'in! "expected (cell? cell) but got ~s" cell))])
    (register-cell-amb-rewind! cell)
    (let ([domain (cell-state cell)])
      (if (unbound? domain)
          (cell-state-set! cell (apply hash-set item items))
          (let ([items (cons item items)])
            (meta-cond [(fx= (debug-level) 3)
                          (assert (hash-set? domain))
                          (assert (fxpositive? (hash-set-size domain)))])
            (let ([new-domain (hash-set-filter domain (lambda (item) (member item items)))])
              (cond [(zero? (hash-set-size new-domain)) (amb)]
                    [(= (hash-set-size new-domain) (hash-set-size domain)) todo]
                    [else
                      (meta-cond [(fx= (debug-level) 3)
                                    (assert (< 0 (hash-set-size new-domain) (hash-set-size domain)))
                                    (hash-set-for-each new-domain (lambda (item) (assert (member item items))))])
                      (cell-state-set! cell new-domain)]))))))

  (define (observe cell)
    (meta-cond [(zero? (optimize-level))
                  (unless (cell? cell) (assertion-violationf 'observe "expected (cell? cell) but got ~s" cell))])
    (let ([domain (cell-state cell)])
      (if (unbound? domain)
          domain
          (begin
            (meta-cond [(fx= (debug-level) 3)
                          (assert (hash-set? domain))
                          (assert (fxpositive? (hash-set-size domain)))])
            (call/amb<- (lambda (<-) (hash-set-for-each domain <-)))))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-identifier r) textual-output-port)
      (put-char textual-output-port #\:)
      (wr (cell-internal-identifier r) textual-output-port)
      (put-char textual-output-port #\space)
      (if (unbound? (cell-state r))
          (put-string textual-output-port "unbound")
          (begin
            (put-char textual-output-port #\{)
            (hash-set-for-each
              (cell-state r)
              (lambda (item)
                (put-char textual-output-port #\space)
                (wr item textual-output-port)))
            (put-string textual-output-port " }")))
      (put-char textual-output-port #\])))

  (record-type-hash-procedure (record-type-descriptor cell)
    (lambda (r #:hash) (cell-internal-identifier r))))
