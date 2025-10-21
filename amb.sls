#!chezscheme

(library (amb)
  (export amb
          call/amb<-
          amb-backtrack-point
          current-generation
          make-amb-condition
          amb-condition?)

  (import (chezscheme))

  (define-condition-type &amb &condition make-amb-condition amb-condition?)

  (define amb-backtrack-point (make-parameter #f))
  (define generation (make-parameter 0))

  (define (current-generation) (generation))

  (define (backtrack!)
    ((or (amb-backtrack-point)
      (raise (condition (make-amb-condition)
                        (make-message-condition "no solution found")
                        (make-who-condition 'amb))))))

  (define (call/amb<- observer)
    (call/cc
      (lambda (k-observe)
        (observer
          (lambda args
            (call/1cc
              (lambda (k-backtrack)
                (let ([amb-backtrack-point-0 (amb-backtrack-point)]
                      [generation-0 (generation)])
                  (generation (add1 generation-0))
                  (amb-backtrack-point
                    (lambda ()
                      (amb-backtrack-point amb-backtrack-point-0)
                      (generation generation-0)
                      (k-backtrack))))
                (apply k-observe args)))))
        (backtrack!))))

  (define-syntax amb
    (syntax-rules ()
      [(_) (backtrack!)]
      [(_ x) x]
      [(_ e+ ...) (call/amb<- (lambda (<-) (<- e+) ...))])))
