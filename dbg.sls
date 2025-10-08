#!chezscheme

(library (dbg)
  (export dbg todo)

  (import (chezscheme))

  (define-syntax (dbg code)
    (syntax-case code ()
      [(_ e)
        (with-syntax ([me (cond [(syntax->annotation #'e) =>
                                  (lambda (ann) (let-values ([(file line column) (locate-source-object-source (annotation-source ann) #t #f)])
                                                  #`(format #t "\x001B;[33mdbg in ~s on line ~s, character ~s\x001B;[0m:" #,file #,line #,column)))]
                                [else #'(format #t "\x001B;[33mdbg\x001B;[0m:")])])
          #'(call-with-values
              (lambda () e)
              (case-lambda
                [() me (display " N/A") (newline) (values)]
                [(x) me (display " ") (display x) (newline) x]
                [xs me (newline) (parameterize ([pretty-initial-indent 2]) (for-each (lambda (x) (display "  ") (pretty-print x)) xs)) (apply values xs)])))]))

  (define-syntax todo
    (make-variable-transformer
      (lambda (code)
        (let ([ann (syntax->annotation code)])
          (syntax-case code (todo)
            [id (identifier? #'id)
              (if ann
                (let-values ([(file line column) (locate-source-object-source (annotation-source ann) #t #f)])
                  (format #t "\x001B;[34mtodo found in ~s on line ~s, character ~s\x001B;[0m\n" file line column)
                  #`(let ([loc (format "in ~s on line ~s, character ~s" #,file #,line #,column)])
                      (assertion-violationf 'todo "\x001B;[31mreached ~a\x001B;[0m" loc)))
                #'(assertion-violation 'todo "\x001B;[31mreached\x001B;[0m"))]
            [(m id _) (free-identifier=? #'m #'set!) (syntax-violation 'todo "can't mutate immutable expression" code #'id)]
            [(_ msg irritant* ...)
              (begin
                (unless (string? (datum msg)) (syntax-violation 'todo "expected string but got" code #'msg))
                (if ann
                  (let-values ([(file line column) (locate-source-object-source (annotation-source ann) #t #f)])
                    (format #t "\x001B;[34mtodo found in ~s on line ~s, character ~s: \x001B;[35m~a\x001B;[0m\n" file line column (apply format (datum msg) (datum (irritant* ...))))
                    #`(let ([loc (format "in ~s on line ~s, character ~s" #,file #,line #,column)])
                        (assertion-violationf 'todo "\x001B;[31mreached ~a: ~a\x001B;[0m" loc (format msg irritant* ...))))
                  #'(assertion-violationf 'todo "\x001B;[31mreached: ~a: ~a\x001B;[0m" (format msg irritant* ...))))]))))))
