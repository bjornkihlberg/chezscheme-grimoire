#!chezscheme

(library (propagator)
  (export (rename [make-cell cell])
          cell?
          cell-state
          observe
          cell-message!
          cell-set!
          cell-watch!)

  (import (chezscheme)
          (only (amb)
            amb
            amb-generation
            amb-backtrack-point))

  (define-record-type cell
    [fields (mutable generation)
            (mutable state)
            (mutable watcher)
            state-machine]
    [protocol (lambda (new)
                (lambda (state state-machine)
                  (new (amb-generation) state (lambda (#:state) (void)) state-machine)))])

  (define (register-cell-amb-rewind! cell)
    (let ([amb-backtrack-point-0 (amb-backtrack-point)])
      (when amb-backtrack-point-0
        (let ([cell-generation-0 (cell-generation cell)]
              [amb-gen           (amb-generation)])
          (when (< cell-generation-0 amb-gen)
            (let ([cell-state-0          (cell-state          cell)]
                  [cell-watcher-0       (cell-watcher       cell)])
              (cell-generation-set! cell amb-gen)
              (amb-backtrack-point
                (lambda ()
                  (cell-generation-set!    cell cell-generation-0)
                  (cell-state-set!          cell cell-state-0)
                  (cell-watcher-set!       cell cell-watcher-0)
                  (amb-backtrack-point-0)))))))))

  (define (observe x) (if (cell? x) (cell-state x) x))

  (define (cell-message! cell message)
    (let-values ([(update? state) ((cell-state-machine cell) message (cell-state cell))])
      (when update? (cell-set! cell state))))

  (define (cell-set! cell state)
    (register-cell-amb-rewind! cell)
    (cell-state-set! cell state)
    ((cell-watcher cell) state))

  (define (cell-watch! cell watcher)
    (define cw (cell-watcher cell))
    (register-cell-amb-rewind! cell)
    (cell-watcher-set! cell
      (lambda (state)
        (cw state)
        (watcher state))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-generation r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (cell-state r) textual-output-port)
      (put-char textual-output-port #\]))))
