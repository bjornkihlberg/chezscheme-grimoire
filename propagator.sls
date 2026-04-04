#!chezscheme

(library (propagator)
  (export (rename [make-cell cell])
          cell?
          cell-state
          observe
          cell-message!
          cell-watch!
          cell-watcher
          delayed-initialization-reducer)

  (import (chezscheme)
          (only (amb)
            current-amb-generation
            on-backtrack!)
          (dbg))

  (define (delayed-initialization-reducer message state)
    (if state
        'no-change
        `(update ,message)))

  (define (null-watcher #:state) (void))

  (define-record-type cell
    [fields identifier
            (mutable generation)
            (mutable state)
            (mutable watcher)
            state-machine]
    [protocol (lambda (new)
                (case-lambda
                  [(identifier state) (new identifier (current-amb-generation) state null-watcher delayed-initialization-reducer)]
                  [(identifier state state-machine) (new identifier (current-amb-generation) state null-watcher state-machine)]))])

  (define (register-cell-amb-rewind! cell)
    (let ([cell-generation-0 (cell-generation cell)]
          [amb-generation-0  (current-amb-generation)])
      (when (< cell-generation-0 amb-generation-0)
        (let ([cell-state-0    (cell-state   cell)]
              [cell-watcher-0  (cell-watcher cell)])
          (cell-generation-set! cell amb-generation-0)
          (on-backtrack!
            (lambda ()
              (cell-generation-set! cell cell-generation-0)
              (cell-state-set!      cell cell-state-0)
              (cell-watcher-set!    cell cell-watcher-0)))))))

  (define (observe x) (if (cell? x) (cell-state x) x))

  (define (cell-message! cell message)
    (let ([response ((cell-state-machine cell) message (cell-state cell))])
      (case response
        [no-change (void)]
        [else
          (meta-cond [(zero? (optimize-level)) (unless (and (list? response) (pair? response)) (assertion-violationf 'cell-message! "unknown response message from reducer: ~s" response))])
          (record-case response
            [done (state)
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell state)
              (let ([cw (cell-watcher cell)])
                (cell-watcher-set! cell #f)
                (cw state))]
            [update (state)
              (meta-cond [(zero? (optimize-level)) (unless (cell-watcher cell) (assertion-violationf 'cell-message! "cell is done, can't receive update messages: ~s" response))])
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell state)
              ((cell-watcher cell) state)]
            [else
              (meta-cond
                [(zero? (optimize-level)) (assertion-violationf 'cell-message! "unknown response message from reducer: ~s" response)]
                [else (void)])])])))

  (define (cell-watch! cell watcher)
    (define cw (cell-watcher cell))
    (when cw
      (register-cell-amb-rewind! cell)
      (cell-watcher-set! cell
        (lambda (state)
          (cw state)
          (watcher state)))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-identifier r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (cell-state r) textual-output-port)
      (put-char textual-output-port #\]))))
