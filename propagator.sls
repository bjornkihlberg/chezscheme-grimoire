#!chezscheme

(library (propagator)
  (export (rename [make-cell cell])
          cell?
          cell-state
          cell-identifier
          cell-hash
          observe
          cell-message!
          cell-watch!
          cell-watchers
          mutable-cell-on-message
          delayed-initialization-on-message
          unification-on-watch)

  (import (chezscheme)
          (hash-set)
          (only (amb)
            current-amb-generation
            on-backtrack!)
          (dbg))

  (define (mutable-cell-on-message message state)
    (if (equal? message state)
        'no-change
        `(update ,message)))

  (define (delayed-initialization-on-message message state)
    (if (equal? message state)
        'no-change
        `(done ,message)))

  (define (unification-on-watch state watchers)
    (meta-cond [(zero? (optimize-level)) (unless (list? watchers) (assertion-violationf 'unification-on-watch "expected (list? watchers) but got ~s" watchers))])
    (for-each (lambda (watcher)
                (meta-cond [(zero? (optimize-level)) (unless (cell? watcher) (assertion-violationf 'unification-on-watch "expected (cell? watcher) but got ~s" watcher))])
                (cell-message! watcher state))
              watchers))

  (define-record-type cell
    [fields identifier
            hash
            (mutable generation)
            (mutable state)
            (mutable watchers)
            on-watch
            on-message]
    [protocol (lambda (new)
                (lambda (identifier state watchers on-watch on-message)
                  (new identifier (symbol-hash (gensym)) (current-amb-generation) state watchers on-watch on-message)))])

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

  (define (observe x) (if (cell? x) (cell-state x) x))

  (define (cell-message! cell message)
    (let ([response ((cell-on-message cell) message (cell-state cell))])
      (case response
        [no-change (void)]
        [else
          (meta-cond [(zero? (optimize-level)) (unless (and (list? response) (pair? response)) (assertion-violationf 'cell-message! "unknown response message: ~s" response))])
          (record-case response
            [done (state)
              (meta-cond [(zero? (optimize-level)) (unless (cell-watchers cell) (assertion-violationf 'cell-message! "cell is done, can't receive done message: ~s" response))])
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell state)
              (let ([watchers (cell-watchers cell)])
                (cell-watchers-set! cell #f)
                ((cell-on-watch cell) state watchers))]
            [update (state)
              (meta-cond [(zero? (optimize-level)) (unless (cell-watchers cell) (assertion-violationf 'cell-message! "cell is done, can't receive update message: ~s" response))])
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell state)
              ((cell-on-watch cell) state (cell-watchers cell))]
            [else
              (meta-cond
                [(zero? (optimize-level)) (assertion-violationf 'cell-message! "unknown response message: ~s" response)]
                [else (void)])])])))

  (define (cell-watch! cell watchers)
    (let ([cws (cell-watchers cell)])
      (meta-cond [(zero? (optimize-level)) (unless cws (assertion-violationf 'cell-watch! "cell ~s is done, can't receive new watchers" cell))])
      (register-cell-amb-rewind! cell)
      (cell-watchers-set! cell watchers)))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-identifier r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (cell-state r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-hash-procedure (record-type-descriptor cell)
    (lambda (r #:hash) (cell-hash r))))
