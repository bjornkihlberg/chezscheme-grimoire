#!chezscheme

(library (json)
  (export json-null-representation
          read-json)

  (import (chezscheme)
          (dbg))

  (define json-null-representation (make-parameter 'null))

  (define (get-json-datum get-character lookahead-character)
    (define (drop-whitespace)
      (let ([c (lookahead-character)])
        (unless (eof-object? c)
          (when (char-whitespace? c)
            (get-character)
            (drop-whitespace)))))
    (let get-json-datum ()
      (drop-whitespace)
      (let ([c (get-character)])
        (cond [(eof-object? c) c]
              [(or (eq? c #\-) (char-numeric? c))
                (let ([n (string->number
                          (call-with-string-output-port
                            (lambda (textual-output-port)
                              (put-char textual-output-port c)
                              (let loop ()
                                (let ([c (lookahead-character)])
                                  (when (and (not (eof-object? c)) (char-numeric? c))
                                    (put-char textual-output-port (get-character))
                                    (loop))))
                              (when (eq? (lookahead-character) #\.)
                                (put-char textual-output-port (get-character))
                                (let ([c (get-character)])
                                  (assert (char-numeric? c))
                                  (put-char textual-output-port c)
                                  (let loop ()
                                    (let ([c (lookahead-character)])
                                      (when (and (not (eof-object? c)) (char-numeric? c))
                                        (put-char textual-output-port (get-character))
                                        (loop))))))
                              (when (let ([c (lookahead-character)]) (or (eq? c #\e) (eq? c #\E)))
                                (put-char textual-output-port (get-character))
                                (when (eq? (lookahead-character) #\-) (put-char textual-output-port (get-character)))
                                (let ([c (get-character)])
                                  (assert (char-numeric? c))
                                  (put-char textual-output-port c)
                                  (let loop ()
                                    (let ([c (lookahead-character)])
                                      (when (and (not (eof-object? c)) (char-numeric? c))
                                        (put-char textual-output-port (get-character))
                                        (loop)))))))))])
                  (if (and (integer? n) (inexact? n))
                      (inexact->exact n)
                      n))]
              [else
                (case c
                  [#\n
                    (assert (eq? (get-character) #\u))
                    (assert (eq? (get-character) #\l))
                    (assert (eq? (get-character) #\l))
                    (json-null-representation)]
                  [#\t
                    (assert (eq? (get-character) #\r))
                    (assert (eq? (get-character) #\u))
                    (assert (eq? (get-character) #\e))
                    #t]
                  [#\f
                    (assert (eq? (get-character) #\a))
                    (assert (eq? (get-character) #\l))
                    (assert (eq? (get-character) #\s))
                    (assert (eq? (get-character) #\e))
                    #f]
                  [#\"
                    (call-with-string-output-port
                      (lambda (textual-output-port)
                        (let loop ()
                          (let ([c (get-character)])
                            (assert (char? c))
                            (assert (not (eq? c #\newline)))
                            (unless (eq? c #\")
                              (case c
                                [#\\
                                  (put-char textual-output-port
                                    (let ([c (get-character)])
                                      (case c
                                        [#\" #\"]
                                        [#\\ #\\]
                                        [#\/ #\/]
                                        [#\n #\newline]
                                        [#\b #\backspace]
                                        [#\f #\page]
                                        [#\r #\return]
                                        [#\t #\tab]
                                        [#\u
                                          (let ([s (make-string 4)])
                                            (do ([i 0 (fx1+ i)])
                                                ((fx= i 4)
                                                  (integer->char (assert (string->number s 16))))
                                              (let ([c (get-character)])
                                                (assert (char? c))
                                                (string-set! s i c))))]
                                        [else (assertion-violationf
                                                'read-json
                                                "unknown escape sequence \\~a"
                                                c)])))]
                                [else (put-char textual-output-port c)])
                              (loop))))))]
                  [#\[
                    (drop-whitespace)
                    (let ([c (lookahead-character)])
                      (assert (not (eof-object? c)))
                      (if (eq? c #\])
                          (begin (get-character) '#())
                          (let loop ([n 0] [acc '()])
                            (let ([item (get-json-datum)])
                              (assert (not (eof-object? item)))
                              (drop-whitespace)
                              (let ([c (get-character)])
                                (case c
                                  [#\]
                                    (let ([result (make-vector (fx1+ n))])
                                      (do ([i n (fx1- i)] [acc (cons item acc) (cdr acc)])
                                          ((null? acc) result)
                                        (vector-set! result i (car acc))))]
                                  [else
                                    (assert (eq? c #\,))
                                    (loop (fx1+ n) (cons item acc))]))))))]
                  [#\{
                    (drop-whitespace)
                    (let ([c (lookahead-character)])
                      (assert (not (eof-object? c)))
                      (if (eq? c #\})
                          (begin (get-character) '())
                          (let loop ([acc '()])
                            (let ([item-key (get-json-datum)])
                              (assert (string? item-key))
                              (drop-whitespace)
                              (assert (eq? (get-character) #\:))
                              (let ([item-value (get-json-datum)])
                                (assert (not (eof-object? item-value)))
                                (drop-whitespace)
                                (let ([c (get-character)])
                                  (case c
                                    [#\} (cons (cons item-key item-value) acc)]
                                    [else
                                      (assert (eq? c #\,))
                                      (loop (cons (cons item-key item-value) acc))])))))))]
                  [else
                    (assertion-violationf
                      'read-json
                      "illegal token ~a"
                      c)])]))))

  (define (read-json input)
    (meta-cond [(zero? (optimize-level))
                  (unless (or (string? input) (input-port? input))
                    (assertion-violationf
                      'read-json
                      "expected (or (string? input) (input-port? input)) but got ~s"
                      input))])
    (cond [(string? input)
            (let ([input (open-string-input-port input)])
              (get-json-datum
                (lambda () (get-char input))
                (lambda () (lookahead-char input))))]
          [(textual-port? input)
            (get-json-datum
              (lambda () (get-char input))
              (lambda () (lookahead-char input)))]
          [else
            (assert (binary-port? input))
            (get-json-datum
              (lambda () (integer->char (get-u8 input)))
              (lambda () (integer->char (lookahead-u8 input))))])))
