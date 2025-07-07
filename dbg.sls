#!chezscheme

(library (dbg)
  (export dbg)

  (import (chezscheme))

  (define-syntax (dbg code)
    (syntax-case code ()
      [(_ e)
        (let ([ann (syntax->annotation #'e)])
          (if ann
              (let-values ([(file line column) (locate-source-object-source (annotation-source ann) #t #f)])
                #`(let ([x e])
                    (format #t "\x001B;[33mdbg in ~s on line ~s, character ~s\x001B;[0m: ~s\n" #,file #,line #,column x)
                    x))
              #`(let ([x e])
                  (format #t "\x001B;[33mdbg: ~s\x001B;[0m\n" x)
                  x)))])))
