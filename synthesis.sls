#!chezscheme

(library (synthesis)
  (export synthesizer)

  (import (chezscheme)
          (stream)
          (monad)
          (dbg))

  (define (synthesizer expression generators)
    (meta-cond [(zero? (optimize-level))
                  (unless (annotation? expression) (assertion-violationf 'synthesizer "expected (annotation? expression) but got ~s" expression))
                  (unless (stream? generators) (assertion-violationf 'synthesizer "expected (stream? generators) but got ~s" generators))])
    (syntax-case expression (lambda)
      [(lambda . es)
        (syntax-case #'es ()
          [((arg* ...) e e* ...)
            (let-values ([(args alist-arg/type)
                            (let loop ([args #'(arg* ...)] [arg-acc '()] [alist-arg/type-acc '()])
                              (if (null? args)
                                  (values (reverse arg-acc) (reverse alist-arg/type-acc))
                                  (syntax-case (car args) ()
                                    [(arg type)
                                      (let ([arg-datum (datum arg)])
                                        (syntax-case #'type ()
                                          [#(t t* ...)
                                            (if (symbol? (datum t))
                                                (loop (cdr args)
                                                      (cons #'arg arg-acc)
                                                      (cons (cons arg-datum (datum (t t* ...))) alist-arg/type-acc))
                                                (syntax-violation 'synthesizer "expected symbol? but got" #'t))]
                                          [_ (syntax-violation 'synthesizer "expected #(t t* ...) but got" #'type)]))]
                                    [arg
                                      (let ([arg-datum (datum arg)])
                                        (loop (cdr args)
                                              (cons #'arg arg-acc)
                                              alist-arg/type-acc))])))])
              (let loop ([arg-datums (map syntax->datum args)] [args args])
                (unless (null? arg-datums)
                  (if (memq (car arg-datums) (cdr arg-datums))
                      (syntax-violation 'synthesizer "expected unique identifiers but got" (car args))
                      (loop (cdr arg-datums) (cdr args)))))
              (let ([generator
                      (lambda (type)
                        (stream-flat-map
                          (lambda (arg/type)
                            (let loop ([a type] [b (cdr arg/type)])
                              (cond [(null? a) (stream (car arg/type))]
                                    [(null? b) (stream)]
                                    [(equal? (car a) (car b)) (loop (cdr a) (cdr b))]
                                    [else (stream)])))
                          (let loop ([alist-arg/type alist-arg/type])
                            (if (null? alist-arg/type)
                                (stream)
                                (stream-cons* (car alist-arg/type) (loop (cdr alist-arg/type)))))))])
                (let ([args-stripped (map annotation-stripped args)]
                      [generators (stream-cons* generator generators)])
                  (let loop ([es #'(e e* ...)] [acc '()] [acc-stripped '()])
                    (if (null? es)
                        (stream (make-annotation
                                  `(lambda ,args ,@(reverse acc))
                                  (annotation-source expression)
                                  `(lambda ,args-stripped ,@(reverse acc-stripped))))
                        (monad stream-flat-map
                          (<- e (synthesizer (car es) generators))
                          (loop (cdr es)
                                (cons e acc)
                                (cons (annotation-stripped e) acc-stripped))))))))]
          [_ (syntax-violation 'synthesizer "expected (lambda (arg* ...) body body* ...) but got" expression)])]
      [(e e* ...)
        (let loop ([es #'(e e* ...)] [acc '()])
          (if (null? es)
              (let ([acc (reverse acc)])
                (stream (make-annotation
                          acc
                          (annotation-source expression)
                          (map annotation-stripped acc))))
              (monad stream-flat-map
                (<- e (synthesizer (car es) generators))
                (loop (cdr es) (cons e acc)))))]
      [#(e* ...)
        (let ([type (datum (e* ...))])
          (unless (pair? type) (syntax-violation 'synthesizer "expected one or more elements but got" expression))
          (unless (symbol? (car type)) (syntax-violation 'synthesizer "only identifiers allowed" (car #'(e* ...))))
          (monad stream-flat-map
            (<- generator generators)
            (<- candidate (generator type))
            (synthesizer
              (make-annotation
                candidate
                (annotation-source expression)
                candidate)
              generators)))]
      [_ (stream expression)])))
