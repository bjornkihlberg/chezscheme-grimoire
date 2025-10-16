#!chezscheme

(library (utilities)
  (export vector-fold-left
          ~>
          ~~>
          displayln
          displayln-red
          displayln-green
          displayln-yellow
          displayln-blue
          displayln-purple
          displayln-cyan
          displayln-grey
          begin0
          let/defer)

  (import (chezscheme))

  (define (displayln x) (display x) (newline))

  (define (displayln-red x)
    (display "\x1B;[31m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-green x)
    (display "\x1B;[32m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-yellow x)
    (display "\x1B;[33m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-blue x)
    (display "\x1B;[34m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-purple x)
    (display "\x1B;[35m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-cyan x)
    (display "\x1B;[36m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define (displayln-grey x)
    (display "\x1B;[37m")
    (display x)
    (display "\x1B;[0m")
    (newline))

  (define-syntax (~> code)
    (syntax-case code ()
      [(m e e* ...)
        (with-implicit (m <>)
          (let loop ([es #'(e e* ...)])
            (syntax-case es ()
              [(e) #'e]
              [(e e* ...) #`(let ([<> e]) #,(loop #'(e* ...)))])))]))

  (define-syntax (~~> code)
    (syntax-case code ()
      [(m e e* ...)
        (with-implicit (m <>)
          #`(lambda (<>)
              #,(let loop ([es #'(e e* ...)])
                  (syntax-case es ()
                    [(e) #'e]
                    [(e e* ...) #`(let ([<> e]) #,(loop #'(e* ...)))]))))]))

  (define (vector-fold-left f acc xs . xss)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (for-all vector? (cons xs xss)) (assertion-violationf 'vector-fold-left "expected vectors but got ~s" (cons xs xss)))
        (unless (procedure? f) (assertion-violationf 'vector-fold-left "expected procedure but got ~s" f))
        (unless (logbit? (+ 2 (length xss)) (procedure-arity-mask f)) (assertion-violationf 'vector-fold-left "expected procedure arity = ~s" (+ 2 (length xss))))])
    (let* ([xss (cons xs xss)] [n (apply min (map vector-length xss))])
      (do ([i 0 (add1 i)] [acc acc (apply f acc (map (lambda (xs) (vector-ref xs i)) xss))])
          ((>= i n) acc))))

  (define-syntax begin0
    (syntax-rules ()
      [(_ body body* ...)
        (call-with-values
          (lambda () body)
          (lambda results
            body* ...
            (apply values results)))]))

  (define-syntax let/defer
    (syntax-rules ()
      [(_ () body body* ...) (let () body body* ...)]
      [(_ ([acquire release] binding* ...) body body* ...)
        (dynamic-wind
          (lambda () acquire)
          (lambda () (let/defer (binding* ...) body body* ...))
          (lambda () release))]
      [(_ ([var acquire release] binding* ...) body body* ...)
        (let ([var #f])
          (dynamic-wind
            (lambda () (unless var (set! var acquire)))
            (lambda () (let/defer (binding* ...) body body* ...))
            (lambda () (when var release (set! var #f)))))])))
