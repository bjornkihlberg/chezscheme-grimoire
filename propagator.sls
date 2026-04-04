#!chezscheme

(library (propagator)
  (export (rename [make-cell cell])
          cell?
          cell-state
          cell-identifier
          observe
          cell-message!
          cell-watch!
          cell-watchers
          mutable-cell-on-message
          delayed-initialization-on-message
          unification-on-watch
          message?
          (rename [make-message-no-change message-no-change])
          message-no-change?
          (rename [make-message-contradiction message-contradiction])
          message-contradiction?
          (rename [make-message-update message-update])
          message-update?
          message-update-state
          (rename [make-message-finalize message-finalize])
          message-finalize?
          message-finalize-state)

  (import (chezscheme)
          (hash-set)
          (only (amb)
            amb
            current-amb-generation
            on-backtrack!)
          (dbg))

  (define-record-type message)

  (define-record-type message-no-change
    [parent message])

  (define-record-type message-contradiction
    [parent message])

  (define-record-type message-update
    [parent message]
    [fields state])

  (define-record-type message-finalize
    [parent message]
    [fields state])

  (define (mutable-cell-on-message message state)
    (if (equal? message state)
        (make-message-no-change)
        (make-message-update message)))

  (define (delayed-initialization-on-message message state)
    (if (equal? message state)
        (make-message-no-change)
        (make-message-finalize message)))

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
      (meta-cond [(zero? (optimize-level)) (unless (message? response) (assertion-violationf 'cell-message! "expected (message? response) but got ~s" response))])
      (cond [(message-contradiction? response) (amb)]
            [(message-update? response)
              (meta-cond [(zero? (optimize-level)) (unless (cell-watchers cell) (assertion-violationf 'cell-message! "cell is finalized, can't receive message ~s" response))])
              (let ([state (message-update-state response)])
                (register-cell-amb-rewind! cell)
                (cell-state-set! cell state)
                ((cell-on-watch cell) state (cell-watchers cell)))]
            [(message-finalize? response)
              (meta-cond [(zero? (optimize-level)) (unless (cell-watchers cell) (assertion-violationf 'cell-message! "cell is finalized, can't receive message ~s" response))])
              (let ([state (message-finalize-state response)])
                (register-cell-amb-rewind! cell)
                (cell-state-set! cell state)
                (let ([watchers (cell-watchers cell)])
                  (cell-watchers-set! cell #f)
                  ((cell-on-watch cell) state watchers)))]
            [else (assert (message-no-change? response))])))

  (define (cell-watch! cell watchers)
    (let ([cws (cell-watchers cell)])
      (meta-cond [(zero? (optimize-level)) (unless cws (assertion-violationf 'cell-watch! "cell ~s is done, can't receive new watchers" cell))])
      (register-cell-amb-rewind! cell)
      (cell-watchers-set! cell watchers)))

  (record-type-equal-procedure (record-type-descriptor message-finalize)
    (lambda (a b e?) (e? (message-finalize-state a) (message-finalize-state b))))

  (record-type-equal-procedure (record-type-descriptor message-update)
    (lambda (a b e?) (e? (message-update-state a) (message-update-state b))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-identifier r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (cell-state r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-hash-procedure (record-type-descriptor cell)
    (lambda (r #:hash) (cell-hash r))))
