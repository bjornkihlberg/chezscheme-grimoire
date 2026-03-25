#!chezscheme

(library (stream)
  (export (rename [create-stream stream])
          make-stream
          stream?
          stream-pair?
          stream-null?
          stream-head
          stream-tail
          stream->list
          stream-cons*
          stream-take
          stream-drop
          stream-take-while
          stream-drop-while
          stream-map
          stream-filter
          stream-fold-left
          stream-append
          stream-join
          stream-flat-map
          stream-interleave
          stream-for-each
          textual-input-port->stream
          binary-input-port->stream)

  (import (chezscheme)
          (only (monad) monad <-))

  (define-record-type stream
    [fields thunk]
    [opaque #t])

  (define stream-null (make-stream (lambda () '())))

  (define-syntax create-stream
    (syntax-rules ()
      [(_) stream-null]
      [(_ e e* ...) (make-stream (delay (cons (delay e) (create-stream e* ...))))]))

  (define (stream-pair? xs) (and (stream? xs) (pair? ((stream-thunk xs)))))

  (define (stream-null? xs) (and (stream? xs) (null? ((stream-thunk xs)))))

  (define (stream-head xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream-pair? xs) (assertion-violationf 'stream-head "argument ~s is not a stream pair" xs))])
    ((car ((stream-thunk xs)))))

  (define (stream-tail xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream-pair? xs) (assertion-violationf 'stream-tail "argument ~s is not a stream pair" xs))])
    (cdr ((stream-thunk xs))))

  (define (stream->list xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (assertion-violationf 'stream->list "argument ~s is not a stream" xs))])
    (if (stream-null? xs) '() (cons (stream-head xs) (stream->list (stream-tail xs)))))

  (define-syntax stream-cons*
    (syntax-rules ()
      [(_ e) e]
      [(_ e e* ...) (make-stream (delay (cons (delay e) (stream-cons* e* ...))))]))

  (define (stream-take n xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (number? n) (exact? n) (nonnegative? n)) (assertion-violationf 'stream-take "argument n = ~s is not a nonnegative integer" n))])
    (let loop ([n n] [xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (assertion-violationf 'stream-take "argument xs = ~s is not a stream" xs))])
      (if (and (positive? n) (stream-pair? xs))
          (stream-cons* (stream-head xs) (loop (sub1 n) (stream-tail xs)))
          (create-stream))))

  (define (stream-drop n xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (number? n) (exact? n) (nonnegative? n)) (assertion-violationf 'stream-drop "argument n = ~s is not a nonnegative integer" n))])
    (let loop ([n n] [xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (assertion-violationf 'stream-drop "argument xs = ~s is not a stream" xs))])
      (if (and (positive? n) (stream-pair? xs))
          (loop (sub1 n) (stream-tail xs))
          xs)))

  (define (stream-take-while predicate xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? predicate) (logbit? 1 (procedure-arity-mask predicate))) (assertion-violationf 'stream-take-while "argument predicate = ~s is not a 1-arity procedure" predicate))])
    (let loop ([xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (assertion-violationf 'stream-take-while "argument xs = ~s is not a stream" xs))])
      (make-stream
        (delay
          (if (and (stream-pair? xs) (predicate (stream-head xs)))
              (cons (delay (stream-head xs)) (loop (stream-tail xs)))
              '())))))

  (define (stream-drop-while predicate xs)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? predicate) (logbit? 1 (procedure-arity-mask predicate))) (assertion-violationf 'stream-drop-while "argument predicate = ~s is not a 1-arity procedure" predicate))
                  (unless (stream? xs) (assertion-violationf 'stream-drop-while "argument xs = ~s is not a stream" xs))])
    (make-stream
      (delay
        (let loop ([xs xs])
          (if (and (stream-pair? xs) (predicate (stream-head xs)))
              (loop (stream-tail xs))
              ((stream-thunk xs)))))))

  (define (stream-map f xs . xss)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? f) (logbit? (add1 (length xss)) (procedure-arity-mask f))) (assertion-violationf 'stream-map "argument f = ~s is not a ~s-arity procedure" f (add1 (length xss))))
                  (for-each (lambda (xs) (unless (stream? xs) (assertion-violationf 'stream-map "argument ~s is not a stream" xs)))
                            (cons xs xss))])
    (let loop ([xss (cons xs xss)])
      (make-stream
        (delay
          (if (for-all stream-pair? xss)
              (cons (delay (apply f (map stream-head xss))) (loop (map stream-tail xss)))
              '())))))

  (define (stream-filter f xs)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? f) (logbit? 1 (procedure-arity-mask f))) (assertion-violationf 'stream-filter "argument f = ~s is not a 1-arity procedure" f))
                  (unless (stream? xs) (assertion-violationf 'stream-filter "argument xs = ~s is not a stream" xs))])
    (let loop ([xs xs])
      (make-stream
        (delay
          (if (stream-pair? xs)
              (if (f (stream-head xs))
                  (cons (car ((stream-thunk xs))) (loop (stream-tail xs)))
                  ((stream-thunk (loop (stream-tail xs)))))
              '())))))

  (define (stream-fold-left f acc xs . xss)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? f) (logbit? (+ (length xss) 2) (procedure-arity-mask f))) (assertion-violationf 'stream-fold-left "argument f = ~s is not a ~s-arity procedure" f (+ (length xss) 2)))
                  (for-each (lambda (xs) (unless (stream? xs) (assertion-violationf 'stream-fold-left "argument ~s is not a stream" xs)))
                            (cons xs xss))])
    (let loop ([acc acc] [xss (cons xs xss)])
      (if (for-all stream-pair? xss)
          (loop (apply f acc (map stream-head xss)) (map stream-tail xss))
          acc)))

  (define stream-append
    (case-lambda
      [(xs)
        (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (assertion-violationf 'stream-append "argument xs = ~s is not a stream" xs))])
        xs]
      [(xs0 xs1)
        (meta-cond [(= (optimize-level) 0)
                      (unless (stream? xs0) (assertion-violationf 'stream-append "argument ~s is not a stream" xs0))
                      (unless (stream? xs1) (assertion-violationf 'stream-append "argument ~s is not a stream" xs1))])
        (make-stream
          (delay
            (if (stream-pair? xs0)
                (cons (delay (stream-head xs0)) (stream-append (stream-tail xs0) xs1))
                (force (stream-thunk xs1)))))]
      [(xs0 xs1 . xss) (stream-append xs0 (apply stream-append xs1 xss))]))

  (define (stream-join xss)
    (make-stream
      (delay
        (if (stream-pair? xss)
            (let loop ([xs (stream-head xss)])
              (if (stream-pair? xs)
                  (cons (delay (stream-head xs)) (make-stream (delay (loop (stream-tail xs)))))
                  (force (stream-thunk (stream-join (stream-tail xss))))))
            '()))))

  (define (stream-flat-map f xs)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? f) (logbit? 1 (procedure-arity-mask f))) (assertion-violationf 'stream-flat-map "argument f = ~s is not a 1-arity procedure" f))
                  (unless (stream? xs) (assertion-violationf 'stream-flat-map "argument xs = ~s is not a stream" xs))])
    (stream-join (stream-map f xs)))

  (define (stream-interleave xs0 xs1 . xss)
    (meta-cond [(= (optimize-level) 0)
                  (for-each (lambda (xs) (unless (stream? xs) (assertion-violationf 'stream-interleave "expected stream? but got ~s" xs)))
                            (cons* xs0 xs1 xss))])
    (let outer-loop ([xss (cons* xs0 xs1 xss)] [acc '()])
      (make-stream
        (delay
          (let inner-loop ([xss xss])
            (if (null? xss)
                (if (null? acc) '() (force (stream-thunk (outer-loop (reverse acc) '()))))
                (let ([x/xs (force (stream-thunk (car xss)))])
                  (if (null? x/xs)
                      (inner-loop (cdr xss))
                      (cons (car x/xs) (outer-loop (cdr xss) (cons (stream-tail (car xss)) acc)))))))))))

  (define (stream-for-each f xs . xss)
    (meta-cond [(= (optimize-level) 0)
                  (unless (and (procedure? f) (logbit? (add1 (length xss)) (procedure-arity-mask f))) (assertion-violationf 'stream-for-each "argument f = ~s is not a ~s-arity procedure" f (add1 (length xss))))
                  (for-each (lambda (xs) (unless (stream? xs) (assertion-violationf 'stream-for-each "argument ~s is not a stream" xs)))
                            (cons xs xss))])
    (let loop ([xss (cons xs xss)])
      (when (for-all stream-pair? xss)
        (apply f (map stream-head xss))
        (loop (map stream-tail xss)))))

  (define (textual-input-port->stream tip)
    (meta-cond [(= (optimize-level) 0) (unless (and (input-port? tip) (textual-port? tip)) (assertion-violationf 'textual-input-port->stream "argument tip = ~s is not a textual input port" tip))])
    (let loop ()
      (let ([c (get-char tip)])
        (if (eof-object? c)
            (create-stream)
            (stream-cons* c (loop))))))

  (define (binary-input-port->stream bip)
    (meta-cond [(= (optimize-level) 0) (unless (and (input-port? bip) (binary-port? bip)) (assertion-violationf 'binary-input-port->stream "argument bip = ~s is not a binary input port" bip))])
    (let loop ()
      (let ([i (get-u8 bip)])
        (if (eof-object? i)
            (create-stream)
            (stream-cons* i (loop)))))))
