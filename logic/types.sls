#!chezscheme

(library (logic types)
  (export make-type
          type?
          type-identifier
          make-type-variable
          type-variable?)

  (import (chezscheme)
          (stream)
          (hash-set)
          (hash-map)
          (propagator)
          (amb)
          (only (utilities) ~~> option)
          (dbg))

  (define (attribute-reducer state message)
    (meta-cond [(fx= (debug-level) 3)
                  (assert (hash-map? state))
                  (assert (pair? message))
                  (assert (type? (car message)))
                  (assert (hash-set? (cdr message)))
                  (assert (fxpositive? (hash-set-size (cdr message))))])
    (cond [(hash-map-lookup state (car message)) =>
            (lambda (type/old-alts)
              (let ([old-alts (cdr type/old-alts)]
                    [new-alts (cdr message)])
                (cond [(equal? old-alts new-alts) no-change-response]
                      [(hash-set-for-all new-alts (~~> (hash-set-contains? old-alts <>)))
                        (make-update-response (hash-map-insert state message))]
                      [else contradiction-response])))]
          [else (make-update-response (hash-map-insert state message))]))

  (define (type-variable-reducer state message)
    (assert (type? message))
    (cond [(unbound? state) (make-finalization-response message)]
          [(equal? (equal? state message) no-change-response)]
          [else contradiction-response]))

  (define-record-type type-variable
    [parent cell]
    [protocol (lambda (new)
                (lambda (identifier)
                  (assert (symbol? identifier))
                  ((new identifier type-variable-reducer))))])

  (define-record-type type
    [fields identifier]
    [protocol (lambda (new)
                (lambda (identifier)
                  (assert (symbol? identifier))
                  (new identifier)))])

  (export type-o)

  (define (type-o t)
    (if (cell? t)
        (unless (type-variable? t) (amb))
        (unless (type? t) (amb))))

  (define (type-constraint t key observer)
    (type-o t)
    (if (cell? t)
        (add-observer! t key (lambda () (observer (cell-state t))))
        (observer t)))

  (define types-of-types (make-cell 'types-of-types attribute-reducer (hash-map)))

  (export nominal-type-o)

  (define (nominal-type-o t)
    (type-o t)
    (if (cell? t)
        (add-observer! t '#:nominal-type-o (lambda () (nominal-type-o (cell-state t))))
        (send-message! types-of-types (cons t (hash-set 'nominal)))))

  (export for-all-type-o)

  (define (for-all-type-o t)
    (type-o t)
    (if (cell? t)
        (add-observer! t '#:for-all-type-o (lambda () (for-all-type-o (cell-state t))))
        (send-message! types-of-types (cons t (hash-set 'for-all)))))

  (record-type-equal-procedure (record-type-descriptor type)
    (lambda (a b #:e?) (symbol=? (type-identifier a) (type-identifier b))))

  (record-type-hash-procedure (record-type-descriptor type)
    (lambda (r #:hash) (symbol-hash (type-identifier r))))

  (record-writer (record-type-descriptor type)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[type ")
      (wr (type-identifier r) textual-output-port)
      (put-char textual-output-port #\]))))
