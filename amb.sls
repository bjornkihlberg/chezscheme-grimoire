#!chezscheme

(library (amb)
  (export amb
          call/amb<-
          backtrack-point
          make-amb-condition
          amb-condition?)

  (import (chezscheme))

  (define-condition-type &amb &condition make-amb-condition amb-condition?)

  (define backtrack-point (make-parameter #f))

  (define (backtrack!)
    ((or (backtrack-point)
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
                (let ([backtrack-point-0 (backtrack-point)])
                  (backtrack-point (lambda () (backtrack-point backtrack-point-0) (k-backtrack))))
                (apply k-observe args)))))
        (backtrack!))))

  (define-syntax amb
    (syntax-rules ()
      [(_) (backtrack!)]
      [(_ e+ ...) (call/amb<- (lambda (<-) (<- e+) ...))])))
