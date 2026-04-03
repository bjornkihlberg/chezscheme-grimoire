#!chezscheme

(library (amb)
  (export amb
          call/amb<-
          current-amb-generation
          amb-condition?
          on-backtrack!
          delimit-amb
          cut!)

  (import (chezscheme))

  (define-condition-type &amb &condition make-amb-condition amb-condition?)

  (define (terminal-backtrack) (raise (make-amb-condition)))

  (define amb-backtrack-point (make-parameter terminal-backtrack))
  (define generation (box 0))

  (define (current-amb-generation) (unbox generation))

  (define (on-backtrack! thunk)
    (let ([amb-backtrack-point-0 (amb-backtrack-point)])
      (amb-backtrack-point
        (delay (begin (thunk) (amb-backtrack-point-0))))))

  (define (backtrack!) ((amb-backtrack-point)))

  (define (cut!) (amb-backtrack-point terminal-backtrack))

  (define-syntax delimit-amb
    (syntax-rules ()
      [(_ body body* ...)
        (parameterize ([amb-backtrack-point terminal-backtrack])
          body body* ...)]))

  (define (call/amb<- observer)
    (call/cc
      (lambda (k-observe)
        (observer
          (lambda (e)
            (call/1cc
              (lambda (k-backtrack)
                (set-box! generation (add1 (unbox generation)))
                (let ([amb-backtrack-point-0 (amb-backtrack-point)])
                  (amb-backtrack-point
                    (delay (begin (amb-backtrack-point amb-backtrack-point-0)
                                  (set-box! generation (sub1 (unbox generation)))
                                  (k-backtrack)))))
                (k-observe (e))))))
        (backtrack!))))

  (define-syntax amb
    (syntax-rules ()
      [(_) (backtrack!)]
      [(_ x) x]
      [(_ e+ ...) (call/amb<- (lambda (<-) (<- (lambda () e+)) ...))])))
