#!chezscheme

(library (utilities)
  (export vector-fold-left
          vector-fold-right
          vector-for-all
          option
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
          unique-identifiers?
          bitwise-nth-bit
          begin0
          let*/critical-defer
          let/defer
          define/kwargs
          remove1
          intersection)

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

  (define (unique-identifiers? ids)
    (and (for-all identifier? ids)
      (let loop ([ids ids])
        (or (null? ids)
            (and (not (exists (~~> (free-identifier=? <> (car ids))) (cdr ids)))
              (loop (cdr ids)))))))

  (define (bitwise-nth-bit bits nth)
    (meta-cond [(zero? (optimize-level))
                  (unless (and (number? bits) (exact? bits) (positive? bits)) (assertion-violationf 'bitwise-nth-bit "expected bits to be exact positive number but got ~s" bits))
                  (unless (and (number? nth) (exact? nth) (nonnegative? nth)) (assertion-violationf 'bitwise-nth-bit "expected nth to be exact nonnegative number but got ~s" nth))])
    (let loop ([nth nth] [i (bitwise-first-bit-set bits)])
      (if (zero? nth)
          (and (bitwise-bit-set? bits i) i)
          (let ([bits (bitwise-arithmetic-shift-right bits (add1 i))])
            (and (positive? bits)
              (loop (sub1 nth) (+ (bitwise-first-bit-set bits) 1 i)))))))

  (define-syntax option
    (syntax-rules ()
      [(_ k body* ... body)
        (call/1cc
          (lambda (return)
            (let ([k (lambda (x) (if x x (return #f)))])
              body* ... body)))]))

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
        (unless (apply = (map vector-length (cons xs xss))) (assertion-violationf 'vector-fold-left "expected same length vectors but got ~s" (cons xs xss)))
        (unless (procedure? f) (assertion-violationf 'vector-fold-left "expected procedure but got ~s" f))
        (unless (logbit? (+ 2 (length xss)) (procedure-arity-mask f)) (assertion-violationf 'vector-fold-left "expected procedure arity = ~s" (+ 2 (length xss))))])
    (let ([xss (cons xs xss)])
      (do ([i 0 (add1 i)]
           [acc acc (apply f acc (map (lambda (xs) (vector-ref xs i)) xss))])
          ((>= i (vector-length xs)) acc))))

  (define (vector-fold-right f acc xs . xss)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (for-all vector? (cons xs xss)) (assertion-violationf 'vector-fold-right "expected vectors but got ~s" (cons xs xss)))
        (unless (apply = (map vector-length (cons xs xss))) (assertion-violationf 'vector-fold-right "expected same length vectors but got ~s" (cons xs xss)))
        (unless (procedure? f) (assertion-violationf 'vector-fold-right "expected procedure but got ~s" f))
        (unless (logbit? (+ 2 (length xss)) (procedure-arity-mask f)) (assertion-violationf 'vector-fold-right "expected procedure arity = ~s" (+ 2 (length xss))))])
    (let ([xss (cons xs xss)])
      (do ([i (sub1 (vector-length xs)) (sub1 i)]
           [acc acc (apply f acc (map (lambda (xs) (vector-ref xs i)) xss))])
          ((negative? i) acc))))

  (define (vector-for-all f xs . xss)
    (meta-cond
      [(= (optimize-level) 0)
        (unless (for-all vector? (cons xs xss)) (assertion-violationf 'vector-for-all "expected vectors but got ~s" (cons xs xss)))
        (unless (apply = (map vector-length (cons xs xss))) (assertion-violationf 'vector-for-all "expected same length vectors but got ~s" (cons xs xss)))
        (unless (procedure? f) (assertion-violationf 'vector-for-all "expected procedure but got ~s" f))
        (unless (logbit? (+ 1 (length xss)) (procedure-arity-mask f)) (assertion-violationf 'vector-for-all "expected procedure arity = ~s" (+ 1 (length xss))))])
    (let ([xss (cons xs xss)])
      (do ([i (sub1 (vector-length xs)) (sub1 i)]
           [result #t (apply f (map (lambda (xs) (vector-ref xs i)) xss))])
          ((if result (negative? i) #t) result))))

  (define-syntax begin0
    (syntax-rules ()
      [(_ body body* ...)
        (call-with-values
          (lambda () body)
          (lambda results
            body* ...
            (apply values results)))]))

  (define-syntax (let*/critical-defer code)
    (syntax-case code ()
      [(_ (binding/release binding/release* ...) body body* ...)
        (let loop ([bindings/releases #'(binding/release binding/release* ...)] [vars '()] [bindings '()] [releases '()])
          (if (null? bindings/releases)
              #`(let (#,@vars)
                  (dynamic-wind
                    (lambda () #,@(reverse bindings))
                    (lambda () body body* ...)
                    (lambda () #,@releases)))
              (syntax-case (car bindings/releases) ()
                [(acquire release) (loop (cdr bindings/releases) vars (cons #'acquire bindings) (cons #'release releases))]
                [(var acquire release)
                  (if (identifier? #'var)
                      (loop (cdr bindings/releases) (cons #'(var #f) vars) (cons #'(set! var acquire) bindings) (cons #'release releases))
                      (syntax-violation 'let*/critical-defer "expected identifier but got" (car bindings/releases) #'var))])))]))

  (define-syntax (let/defer code)
    (syntax-case code ()
      [(_ () body body* ...) #'(let () body body* ...)]
      [(_ ([acquire release] clause* ...) body body* ...)
        #'(begin
            acquire
            (let ([result (let/defer (clause* ...) body body* ...)])
              release
              result))]
      [(_ ([var acquire release] clause* ...) body body* ...)
        (if (identifier? #'var)
            #'(let ([var acquire])
                (let ([result (let/defer (clause* ...) body body* ...)])
                  release
                  result))
            (syntax-violation 'let/defer "expected identifier but got" code #'var))]))

  (meta define (keyword? x) (and (identifier? x) (gensym? (syntax->datum x))))

  (meta define (formals->params-and-kws/positions/values params/kwparams)
    (let loop ([params/kwparams params/kwparams] [args '()] [kws/positions/values '()] [position 0])
      (if (null? params/kwparams)
          (values (reverse args) kws/positions/values)
          (syntax-case (car params/kwparams) ()
            [id (identifier? #'id)
              (if (memp (lambda (x) (free-identifier=? x #'id)) args)
                  (syntax-violation 'define/kwargs "duplicate argument identifier" #'id)
                  (loop (cdr params/kwparams) (cons #'id args) kws/positions/values (add1 position)))]
            [[kw id value]
              (cond [(not (keyword? #'kw))
                      (syntax-violation 'define/kwargs "expected gensym identifier" #'kw)]
                    [(assoc (symbol->string (datum kw)) kws/positions/values)
                      (syntax-violation 'define/kwargs "duplicate keyword" #'kw)]
                    [(not (identifier? #'id))
                      (syntax-violation 'define/kwargs "expected identifier"#'id)]
                    [(memp (lambda (x) (free-identifier=? x #'id)) args)
                      (syntax-violation 'define/kwargs "duplicate argument identifier"#'id)]
                    [else (loop (cdr params/kwparams) (cons #'id args) (cons (cons* (symbol->string (datum kw)) position #'value) kws/positions/values) (add1 position))])]
            [else (syntax-violation 'define/kwargs "unexpected argument formal" (car params/kwparams))]))))

  (meta define (arguments->positional-arguments-and-positions/values who keywords/positions positions/values arguments)
    (let loop ([arguments arguments] [positional-arguments '()] [positions/values positions/values])
      (cond [(null? arguments) (values (reverse positional-arguments) positions/values)]
            [(and (keyword? (car arguments)) (assoc (symbol->string (syntax->datum (car arguments))) keywords/positions)) =>
              (lambda (keyword/position)
                (cond [(memp (lambda (x) (and (keyword? x) (string=? (car keyword/position) (symbol->string (syntax->datum x))))) (cdr arguments))
                        (syntax-violation who "multiple occurences of keyword" (car arguments))]
                      [(null? (cdr arguments))
                        (syntax-violation who "keyword may not be last formal in procedure application" (car arguments))]
                      [else (loop (cddr arguments) positional-arguments (cons (cons (cdr keyword/position) (cadr arguments)) positions/values))]))]
            [else (loop (cdr arguments) (cons (car arguments) positional-arguments) positions/values)])))

  (define-syntax (define/kwargs code)
    (syntax-case code ()
      [(_ (f formal* ...) body body* ...) (identifier? #'f)
        (let-values ([(params kws/positions/values) (formals->params-and-kws/positions/values #'(formal* ...))])
          #`(begin
              (define (implementation #,@params) body body* ...)
              (define-syntax f
                (make-variable-transformer
                  (lambda (code)
                    (syntax-case code ()
                      [id (identifier? #'id) #'implementation]
                      [(m id _) (free-identifier=? #'m #'set!) (syntax-violation 'f "may not be redefined" code #'id)]
                      [(_ argument* (... ...))
                        (let ([keywords/positions '#,(map (lambda (kw/position/value) (cons (car kw/position/value) (cadr kw/position/value))) kws/positions/values)]
                              [positions/values (map (lambda (position/datum) (cons (car position/datum) (datum->syntax #'f (cdr position/datum)))) '#,(map cdr kws/positions/values))])
                          (let-values ([(arguments positions/values) (arguments->positional-arguments-and-positions/values 'f keywords/positions positions/values #'(argument* (... ...)))])
                            #`(implementation
                                #,@(let loop ([arguments arguments] [position 0] [acc '()])
                                      (cond [(= position #,(length #'(formal* ...))) (reverse acc)]
                                            [(assq position positions/values) => (lambda (position/value) (loop arguments (add1 position) (cons (cdr position/value) acc)))]
                                            [(null? arguments)
                                              (syntax-violation 'f
                                                (format "expected ~r positional argument~:p but got ~r"
                                                  #,(- (length params) (length kws/positions/values))
                                                  position)
                                                code)]
                                            [else (loop (cdr arguments) (add1 position) (cons (car arguments) acc))])))))]))))))]))

  (define (remove1 x xs)
    (let loop ([acc '()] [xs xs])
      (and (pair? xs)
        (if (equal? x (car xs))
            (let loop ([xs (cdr xs)] [acc acc])
              (if (null? acc) xs (loop (cons (car acc) xs) (cdr acc))))
            (loop (cons (car xs) acc) (cdr xs))))))

  (define (intersection xs ys)
    (let loop ([acc '()] [xs xs])
      (cond [(null? xs) acc]
            [(member (car xs) ys) (loop (cons (car xs) acc) (cdr xs))]
            [else (loop acc (cdr xs))]))))
