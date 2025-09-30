#!chezscheme

(library (prolog core)
  (export (rename [make-cell cell])
          cell?
          cell-binding
          unbound?
          ground?
          ground-value
          observe
          cell-watch!
          cell-set!)

  (import (chezscheme)
          (only (amb) amb amb-generation amb-backtrack-point))

  (define-syntax unbound (identifier-syntax '#:unbound))

  (define (unbound? x) (and (cell? x) (eq? (cell-binding x) unbound)))
  (define (ground? x) (not (unbound? x)))

  (define (ground-value x)
    (cond [(and (cell? x) (cell-binding x)) =>
            (lambda (x)
              (if (eq? x unbound)
                  (assertion-violation 'ground-value "unable to retrieve value from unbound cell")
                  x))]
          [else x]))

  (define-record-type cell
    [fields (mutable generation)
            (mutable binding)
            (mutable watcher)]
    [protocol (lambda (new) (lambda () (new (amb-generation) unbound #f)))])

  (define observe
    (case-lambda
      [(cell) (observe #f)]
      [(cell no-value)
        (unless (cell? cell) (assertion-violationf 'observe "expected cell but got ~s" cell))
        (when (cell-watcher cell) (assertion-violation 'observe "cell is being watched"))
        (let ([binding (cell-binding cell)])
          (if (eq? binding unbound)
              no-value
              binding))]))

  (define (register-cell-amb-rewind! cell)
    (when (unbound? cell)
      (let ([cell-generation-0 (cell-generation cell)]
            [amb-gen (amb-generation)])
        (when (< cell-generation-0 amb-gen)
          (let ([amb-backtrack-point-0 (amb-backtrack-point)])
            (when amb-backtrack-point-0
              (let ([cell-binding-0 (cell-binding cell)]
                    [cell-watcher-0 (cell-watcher cell)])
                (cell-generation-set! cell amb-gen)
                (amb-backtrack-point
                  (lambda ()
                    (cell-generation-set! cell cell-generation-0)
                    (cell-binding-set! cell cell-binding-0)
                    (cell-watcher-set! cell cell-watcher-0)
                    (amb-backtrack-point-0))))))))))

  (define (cell-watch! cell watcher)
    (if (unbound? cell)
        (begin
          (register-cell-amb-rewind! cell)
          (cell-watcher-set! cell
            (cond [(cell-watcher cell) => (lambda (cw) (lambda () (and (cw) (watcher))))]
                  [else watcher])))
        (watcher)))

  (define (cell-set! cell value)
    (if (unbound? cell)
        (begin
          (register-cell-amb-rewind! cell)
          (cell-binding-set! cell value)
          (cond [(cell-watcher cell) => (lambda (cw) (cell-watcher-set! cell #f) (cw))]))
        (unless (equal? value (if (cell? cell) (cell-binding cell) cell)) (amb))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell")
      (when (ground? r)
        (put-char textual-output-port #\space)
        (wr (cell-binding r) textual-output-port))
      (put-char textual-output-port #\]))))
