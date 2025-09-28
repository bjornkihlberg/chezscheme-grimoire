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

  (define (stream-pair? xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-pair? "argument ~s is not a stream" xs))])
    (pair? ((stream-thunk xs))))

  (define (stream-null? xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-null? "argument ~s is not a stream" xs))])
    (null? ((stream-thunk xs))))

  (define (stream-head xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (stream? xs) (stream-pair? xs)) (errorf 'stream-head "argument ~s is not a stream pair" xs))])
    ((car ((stream-thunk xs)))))

  (define (stream-tail xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (stream? xs) (stream-pair? xs)) (errorf 'stream-tail "argument ~s is not a stream pair" xs))])
    (cdr ((stream-thunk xs))))

  (define (stream->list xs)
    (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream->list "argument ~s is not a stream" xs))])
    (if (stream-null? xs) '() (cons (stream-head xs) (stream->list (stream-tail xs)))))

  (define-syntax stream-cons*
    (syntax-rules ()
      [(_ e) e]
      [(_ e e* ...) (make-stream (delay (cons (delay e) (stream-cons* e* ...))))]))

  (define (stream-take n xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (number? n) (exact? n) (nonnegative? n)) (errorf 'stream-take "argument n = ~s is not a nonnegative integer" n))])
    (let loop ([n n] [xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-take "argument xs = ~s is not a stream" xs))])
      (if (and (positive? n) (stream-pair? xs))
          (stream-cons* (stream-head xs) (loop (sub1 n) (stream-tail xs)))
          (create-stream))))

  (define (stream-drop n xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (number? n) (exact? n) (nonnegative? n)) (errorf 'stream-drop "argument n = ~s is not a nonnegative integer" n))])
    (let loop ([n n] [xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-drop "argument xs = ~s is not a stream" xs))])
      (if (and (positive? n) (stream-pair? xs))
          (loop (sub1 n) (stream-tail xs))
          xs)))

  (define (stream-take-while predicate xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? predicate) (logbit? 1 (procedure-arity-mask predicate))) (errorf 'stream-take-while "argument predicate = ~s is not a 1-arity procedure" predicate))])
    (let loop ([xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-take-while "argument xs = ~s is not a stream" xs))])
      (make-stream
        (delay
          (if (and (stream-pair? xs) (predicate (stream-head xs)))
              (cons (delay (stream-head xs)) (loop (stream-tail xs)))
              '())))))

  (define (stream-drop-while predicate xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? predicate) (logbit? 1 (procedure-arity-mask predicate))) (errorf 'stream-drop-while "argument predicate = ~s is not a 1-arity procedure" predicate))])
    (make-stream
      (delay
        (let loop ([xs xs])
          (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-drop-while "argument xs = ~s is not a stream" xs))])
          (if (and (stream-pair? xs) (predicate (stream-head xs)))
              (loop (stream-tail xs))
              ((stream-thunk xs)))))))

  (define (stream-map f xs . xss)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? f) (logbit? (add1 (length xss)) (procedure-arity-mask f))) (errorf 'stream-map "argument f = ~s is not a ~s-arity procedure" f (add1 (length xss))))])
    (let loop ([xss (cons xs xss)])
      (meta-cond [(= (optimize-level) 0) (unless (for-all stream? xss) (errorf 'stream-map "arguments (xs . xss) = ~s are not all streams" xss))])
      (make-stream
        (delay
          (if (for-all stream-pair? xss)
              (cons (delay (apply f (map stream-head xss))) (loop (map stream-tail xss)))
              '())))))

  (define (stream-filter f xs)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? f) (logbit? 1 (procedure-arity-mask f))) (errorf 'stream-filter "argument f = ~s is not a 1-arity procedure" f))])
    (let loop ([xs xs])
      (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-filter "argument xs = ~s is not a stream" xs))])
      (make-stream
        (delay
          (if (stream-pair? xs)
              (if (f (stream-head xs))
                  (cons (car ((stream-thunk xs))) (loop (stream-tail xs)))
                  ((stream-thunk (loop (stream-tail xs)))))
              '())))))

  (define (stream-fold-left f acc xs . xss)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? f) (logbit? (+ (length xss) 2) (procedure-arity-mask f))) (errorf 'stream-fold-left "argument f = ~s is not a ~s-arity procedure" f (+ (length xss) 2)))])
    (let loop ([acc acc] [xss (cons xs xss)])
      (meta-cond [(= (optimize-level) 0) (unless (for-all stream? xss) (errorf 'stream-fold-left "arguments (xs . xss) = ~s are not all streams" xss))])
      (if (for-all stream-pair? xss)
          (loop (apply f acc (map stream-head xss)) (map stream-tail xss))
          acc)))

  (define stream-append
    (case-lambda
      [(xs)
        (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-append "arguments xs = ~s is not a stream" xs))])
        xs]
      [(xs0 xs1)
        (meta-cond [(= (optimize-level) 0) (unless (stream? xs0) (errorf 'stream-append "arguments xs0 = ~s is not a stream" xs0))])
        (meta-cond [(= (optimize-level) 0) (unless (stream? xs1) (errorf 'stream-append "arguments xs1 = ~s is not a stream" xs1))])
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
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? f) (logbit? 1 (procedure-arity-mask f))) (errorf 'stream-flat-map "argument f = ~s is not a 1-arity procedure" f))])
    (meta-cond [(= (optimize-level) 0) (unless (stream? xs) (errorf 'stream-flat-map "arguments xs = ~s is not a stream" xs))])
    (stream-join (stream-map f xs)))

  (define (stream-for-each f xs . xss)
    (meta-cond [(= (optimize-level) 0) (unless (and (procedure? f) (logbit? (add1 (length xss)) (procedure-arity-mask f))) (errorf 'stream-for-each "argument f = ~s is not a ~s-arity procedure" f (add1 (length xss))))])
    (let loop ([xss (cons xs xss)])
      (meta-cond [(= (optimize-level) 0) (unless (for-all stream? xss) (errorf 'stream-flat-map "arguments xss = ~s are not all streams" xss))])
      (when (for-all stream-pair? xss)
        (apply f (map stream-head xss))
        (loop (map stream-tail xss)))))

  (define (textual-input-port->stream tip)
    (meta-cond [(= (optimize-level) 0) (unless (and (textual-port? tip) (input-port? tip)) (errorf 'textual-input-port->stream "argument tip = ~s is not a textual input port" tip))])
    (let loop ()
      (let ([c (get-char tip)])
        (if (eof-object? c)
            (create-stream)
            (stream-cons* c (loop))))))

  (define (binary-input-port->stream bip)
    (meta-cond [(= (optimize-level) 0) (unless (and (binary-port? bip) (input-port? bip)) (errorf 'binary-input-port->stream "argument bip = ~s is not a binary input port" bip))])
    (let loop ()
      (let ([i (get-u8 bip)])
        (if (eof-object? i)
            (create-stream)
            (stream-cons* i (loop)))))))
