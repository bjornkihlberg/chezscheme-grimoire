#!chezscheme

(library (propagator)
  (export cell
          make-cell
          cell?
          cell-state
          cell-finalized?
          unification-inbox
          generic-inbox
          unbound
          unbound?
          send-message!
          no-change-response
          contradiction-response
          make-generic-update-message
          make-generic-finalization-message
          make-update-response
          make-finalization-response
          add-observer!)

  (import (chezscheme)
          (hash-map)
          (only (amb)
            amb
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

  (define-syntax no-change-response (identifier-syntax '#:no-change-response))

  (define-syntax contradiction-response (identifier-syntax '#:contradiction-response))

  (define-record-type generic-update-message
    [fields payload])

  (define-record-type generic-finalization-message
    [fields payload])

  (define-record-type update-response
    [fields payload])

  (define-record-type finalization-response
    [fields payload])

  (define (unification-inbox state message)
    (cond [(unbound? state) (make-finalization-response message)]
          [(equal? state message) no-change-response]
          [else contradiction-response]))

  (define (generic-inbox state message)
    (meta-cond [(zero? (optimize-level))
                  (unless (or (generic-update-message? message)
                              (generic-finalization-message? message))
                    (assertion-violationf
                      'generic-inbox
                      "expected message to be generic-update-message? or generic-finalization-message? but got ~s"
                      message))])
    (if (generic-update-message? message)
        (if (equal? state (generic-update-message-payload message))
            no-change-response
            (make-update-response (generic-update-message-payload message)))
        (if (equal? state (generic-finalization-message-payload message))
            no-change-response
            (make-finalization-response (generic-finalization-message-payload message)))))

  (define-record-type cell
    [fields identifier
            internal-identifier
            inbox
            (mutable generation)
            (mutable state)
            (mutable observers)]
    [protocol (lambda (new)
                (rec make
                  (case-lambda
                    [(identifier) (make identifier generic-inbox)]
                    [(identifier inbox) (make identifier inbox unbound)]
                    [(identifier inbox initial-state)
                      (meta-cond [(zero? (optimize-level))
                                    (unless (symbol? identifier) (assertion-violationf 'make-cell "expected (symbol? identifier) but got ~s" identifier))
                                    (unless (procedure? inbox) (assertion-violationf 'make-cell "expected (procedure? inbox) but got ~s" inbox))
                                    (unless (= (procedure-arity-mask inbox) #b100) (assertion-violationf 'make-cell "expected (= (procedure-arity-mask inbox) #b100) but got ~a" (parameterize ([print-radix 2]) (format #f "~s" (procedure-arity-mask inbox)))))])
                      (new
                        identifier
                        (get-internal-count)
                        inbox
                        (current-amb-generation)
                        initial-state
                        (hash-map))])))])

  (define (cell-finalized? cell)
    (meta-cond [(zero? (optimize-level)) (unless (cell? cell) (assertion-violationf 'cell-finalized? "expected (cell? cell) but got ~s" cell))])
    (not (cell-observers cell)))

  (define (register-cell-amb-rewind! cell)
    (let ([cell-generation-0 (cell-generation cell)]
          [amb-generation-0  (current-amb-generation)])
      (when (< cell-generation-0 amb-generation-0)
        (let ([cell-state-0 (cell-state cell)]
              [cell-observers-0 (cell-observers cell)])
          (cell-generation-set! cell amb-generation-0)
          (on-backtrack!
            (lambda ()
              (cell-generation-set! cell cell-generation-0)
              (cell-state-set! cell cell-state-0)
              (cell-observers-set! cell cell-observers-0)))))))

  (define (send-message! cell message)
    (meta-cond [(zero? (optimize-level)) (unless (cell? cell) (assertion-violationf 'send-message! "expected (cell? cell) but got ~s" cell))])
    (let ([response ((cell-inbox cell) (cell-state cell) message)])
      (cond [(eq? response no-change-response) (void)]
            [(eq? response contradiction-response) (amb)]
            [(cell-finalized? cell) (assertion-violationf 'send-message! "expected no-change or contradiction inbox response from finalized cell ~s but got ~s" cell response)]
            [(update-response? response)
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell (update-response-payload response))
              (hash-map-for-each (cell-observers cell) (lambda (#:key observer) (observer)))]
            [(finalization-response? response)
              (register-cell-amb-rewind! cell)
              (cell-state-set! cell (finalization-response-payload response))
              (let ([observers (cell-observers cell)])
                (cell-observers-set! cell #f)
                (hash-map-for-each observers (lambda (#:key observer) (observer))))]
            [else (assertion-violationf 'send-message! "unknown inbox response ~s from cell ~s" response cell)])))

  (define (add-observer! cell key observer)
    (meta-cond [(zero? (optimize-level))
                  (unless (cell? cell) (assertion-violationf 'add-observer! "expected (cell? cell) but got ~s" cell))
                  (unless (procedure? observer) (assertion-violationf 'add-observer! "expected (procedure? observer) but got ~s" observer))
                  (unless (= (procedure-arity-mask observer) #b1) (assertion-violationf 'add-observer! "expected (= (procedure-arity-mask observer) #b1) but got ~a" (parameterize ([print-radix 2]) (format #f "~s" (procedure-arity-mask observer)))))
                  (unless (cell-finalized? cell)
                    (cond [(hash-map-lookup (cell-observers cell) key) =>
                            (lambda (k/v) (unless (eq? observer (cdr k/v)) (assertion-violationf 'add-observer! "new observer on existing key ~s for cell ~s" key cell)))]))])
    (if (cell-finalized? cell)
        (observer)
        (begin
          (register-cell-amb-rewind! cell)
          (cell-observers-set! cell (hash-map-insert (cell-observers cell) (cons key observer)))
          (unless (unbound? (cell-state cell)) (observer)))))

  (record-writer (record-type-descriptor cell)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[cell ")
      (wr (cell-identifier r) textual-output-port)
      (put-string textual-output-port " #")
      (wr (cell-internal-identifier r) textual-output-port)
      (put-char textual-output-port #\space)
      (wr (cell-state r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-hash-procedure (record-type-descriptor cell)
    (lambda (r #:hash) (cell-internal-identifier r))))
