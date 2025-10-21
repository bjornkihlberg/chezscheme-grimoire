#!chezscheme

(library (amb)
  (export amb
          call/amb<-
          current-amb-generation
          amb-condition?
          on-backtrack!)

  (import (chezscheme))

  (define-condition-type &amb &condition make-amb-condition amb-condition?)

  (define amb-backtrack-point (make-parameter (lambda () (raise (make-amb-condition)))))
  (define generation (box 0))

  (define (current-amb-generation) (unbox generation))

  (define (on-backtrack! thunk)
    (let ([amb-backtrack-point-0 (amb-backtrack-point)])
      (amb-backtrack-point
        (delay (begin (thunk) (amb-backtrack-point-0))))))

  (define (backtrack!) ((amb-backtrack-point)))

  (define (call/amb<- observer)
    (call/cc
      (lambda (k-observe)
        (observer
          (lambda args
            (call/1cc
              (lambda (k-backtrack)
                (set-box! generation (add1 (unbox generation)))
                (let ([amb-backtrack-point-0 (amb-backtrack-point)])
                  (amb-backtrack-point
                    (delay (begin (amb-backtrack-point amb-backtrack-point-0)
                                  (set-box! generation (sub1 (unbox generation)))
                                  (k-backtrack)))))
                (apply k-observe args)))))
        (backtrack!))))

  (define-syntax amb
    (syntax-rules ()
      [(_) (backtrack!)]
      [(_ x) x]
      [(_ e+ ...) (call/amb<- (lambda (<-) (<- e+) ...))])))
