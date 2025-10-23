#!chezscheme

(library (proof-check core)
  (export define/proof-check
          make-proof-checking-environment
          proof-checking
          proof-check-program
          intersect-proofs
          prove!
          effect-active?
          push-effect!
          pop-effect!
          proof-violation-who
          proof-violation
          make-proof-condition
          proof-condition?
          make-dynamic-input
          dynamic-input?
          dynamic-input-name)

  (import (chezscheme)
          (propagator)
          (dbg))

  (define proof-violation-who (make-parameter 'proof-check))

  (define proof-violation
    (case-lambda
      [(message)
        (raise (condition (make-proof-condition)
                          (make-message-condition message)
                          (make-who-condition (proof-violation-who))))]
      [(message irritant . irritants)
        (raise (condition (make-proof-condition)
                          (make-message-condition message)
                          (make-who-condition (proof-violation-who))
                          (make-irritants-condition (cons irritant irritants))))]))

  (define (remove1 x xs)
    (let loop ([acc '()] [xs xs])
      (and (pair? xs)
        (if (equal? x (car xs))
            (let loop ([xs (cdr xs)] [acc acc])
              (if (null? acc) xs (loop (cons (car acc) xs) (cdr acc))))
            (loop (cons (car xs) acc) (cdr xs))))))

  (define (proof-checking-reducer message state)
    (record-case message
      [proof p 
        (cond [(member p (vector-ref vector 0)) (values #f state)]
              [else (values #t (vector-set/copy state 0 (cons p (vector-ref state 0))))])]
      [push-effect e
        (values #t (vector-set/copy state 1 (cons e (vector-ref state 1))))]
      [pop-effect e
        (values #t
          (vector-set/copy state 1
            (or (remove1 e (vector-ref state 1))
                (errorf 'proof-checking-reducer "unable to pop ~s" e))))]
      [else (errorf 'proof-checking-reducer "unknown message ~s" message)]))

  (define (make-proof-checking-environment) (cell '#(() ()) proof-checking-reducer))

  (define proof-checking (make-parameter #f))

  (define-syntax proof-check-program
    (syntax-rules ()
      [(_ body body* ...)
        (parameterize ([proof-checking (make-proof-checking-environment)]) body body* ...)]))

  (define (intersect-proofs state0 state1)
    (let loop ([acc '()] [state0 state0])
      (cond [(null? state0) acc]
            [(member (car state0) state1) (loop (cons (car state0) acc) (cdr state0))]
            [else (loop acc (cdr state0))])))

  (define (prove! relation)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'proof relation)))]
          [else (assertion-violation 'prove! "missing proof checking context")]))

  (define (effect-active? effect)
    (cond [(proof-checking) => (lambda (cell) (not (not (member effect (vector-ref (cell-state cell) 1)))))]
          [else (assertion-violation 'effect-active? "missing proof checking context")]))

  (define (push-effect! effect)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'push-effect effect)))]
          [else (assertion-violation 'push-effect! "missing proof checking context")]))

  (define (pop-effect! effect)
    (cond [(proof-checking) => (lambda (cell) (cell-message! cell (cons 'pop-effect effect)))]
          [else (assertion-violation 'pop-effect! "missing proof checking context")]))

  (define-condition-type &proof &condition make-proof-condition proof-condition?)

  (define-record-type dynamic-input
    [fields name])

  (define-syntax (define/proof-check code)
    (syntax-case code ()
      [(_ (f . args) axiom-expression body body* ...)
        (if (= (optimize-level) 0)
            #'(define (f . args)
                (if (proof-checking)
                    (parameterize ([proof-violation-who 'f])
                      axiom-expression)
                    (let () body body* ...)))
            #'(define (f . args) body body* ...))]))

  (record-writer (record-type-descriptor dynamic-input)
    (lambda (r textual-output-port wr)
      (put-string textual-output-port "#[dynamic-input ")
      (wr (dynamic-input-name r) textual-output-port)
      (put-char textual-output-port #\])))

  (record-type-equal-procedure (record-type-descriptor dynamic-input)
    (lambda (a b e?)
      (e? (dynamic-input-name a)
          (dynamic-input-name b)))))
