#!chezscheme

(library (match)
  (export match -> @ ?)

  (import (chezscheme)
          (only (auxiliary-keywords) -> @ ?)
          (only (stream)
            stream
            stream?
            stream-null?
            stream-pair?
            stream-head
            stream-tail)
          (dbg))

  (define-syntax (when-match code)
    (syntax-case code (quasiquote unquote unquote-splicing stream record-rtd -> ?)
      [(_ value pattern body body* ...) (identifier? #'pattern)
        (if (free-identifier=? #'pattern #'_)
            #'(begin body body* ...)
            #'(let ([pattern value]) body body* ...))]

      [(_ value (? predicate pattern) body body* ...)
        #'(when (predicate value) (when-match value pattern body body* ...))]

      [(_ value (stream) body body* ...)
        #'(when (stream-null? value) body body* ...)]

      [(_ value (stream pattern . patterns) body body* ...)
        #'(when (stream-pair? value)
            (let ([head (stream-head value)]
                  [tail (stream-tail value)])
              (when-match head pattern (when-match tail (stream . patterns) body body* ...))))]

      [(_ value (stream . pattern) body body* ...)
        #'(when (stream? value) (when-match value pattern body body* ...))]

      [(_ value `,pattern body body* ...)
        #'(when-match value pattern body body* ...)]

      [(_ value `(,@pattern) body body* ...)
        #'(when (list? value)
            (when-match value pattern body body* ...))]

      [(_ value `(pattern pattern* ... . patterns) body body* ...)
        #'(when (pair? value)
            (let ([head (car value)]
                  [tail (cdr value)])
              (when-match head `pattern
                (when-match tail `(pattern* ... . patterns) body body* ...))))]

      [(_ value (id expr pattern) body body* ...) (and (identifier? #'id) (free-identifier=? #'id #'->))
        #'(let ([x (expr value)])
            (when-match x pattern body body* ...))]

      [(_ value (id pattern0 pattern1 pattern* ...) body body* ...) (and (identifier? #'id) (free-identifier=? #'id #'@))
        #`(when-match value pattern0
            #,(let loop ([pattern #'pattern1] [patterns #'(pattern* ...)])
                (if (null? patterns)
                    #`(when-match value #,pattern body body* ...)
                    #`(when-match value #,pattern #,(loop (car patterns) (cdr patterns))))))]

      [(_ value pattern body body* ...)
        #'(when (equal? value pattern) body body* ...)]))

  (define-syntax (match code)
    (syntax-case code (?)
      [(_ _) #'(void)]

      [(_ value . clauses) (not (identifier? #'value))
        #'(let ([id value]) (match id . clauses))]

      [(_ value [pattern body body* ...]) (identifier? #'value)
        #'(when-match value pattern body body* ...)]

      [(m value [pattern body body* ...] ...) (identifier? #'value)
        #`(call/1cc
            (lambda (return)
              #,@(map
                  (lambda (clause)
                    (syntax-case clause (?)
                      [[pattern (? test+ body+) ...]
                        #'(when-match value pattern
                            (call-with-values
                              (lambda () (cond [test+ body+] ...))
                              return))]
                      [[pattern body+ ...]
                        #'(when-match value pattern
                            (call-with-values
                              (lambda () body+ ...)
                              return))]))
                  #'([pattern body body* ...] ...))))])))
