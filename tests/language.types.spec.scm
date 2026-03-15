#!chezscheme

(import (chezscheme)
        (language types)
        (prefix (language types core) core:)
        (only (utilities) ~>)
        (dbg))

(print-gensym 'pretty)

(define-syntax (expect-syntax-error code)
  (syntax-case code ()
    [(m msg form expr)
      #'(guard (e [(and (who-condition? e) (eq? (condition-who e) 'm)) (raise e)]
                  [(syntax-violation? e)
                    (unless (equal? (condition-message e) msg)
                      (syntax-error #'msg (format "~s =/=" (condition-message e))))
                    (let ([violation-form (syntax->datum (syntax-violation-form e))])
                      (unless (equal? violation-form 'form)
                        (syntax-error #'form (format "~s =/=" violation-form))))]
                  [else (raise e)])
          expr
          (syntax-violation 'm "expected syntax error in" #'expr))]))

(define-syntax (type code)
  (syntax-case code ()
    [(m expr)
      #'((compile-type-expression #'expr base-environment) '())]))

(expect-syntax-error "unexpected type expression" (1 2 3)
  (type (1 2 3)))

(expect-syntax-error "unknown type constructor" huey
  (type (huey 2 3)))

(assert (eq? (type ()) the-type-void))

(let ([state (core:state)]) (assert (eq? state (core:type>= (type ()) (type ()) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type 5) (type 5) state))))
(assert (not (core:type>= (type 7) (type 4))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type number) (type number) state))))
(assert (not (core:type>= (type 33) (type number))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type number) (type 33) state))))

(let ([type ((compile-type-expression #'x `([,#'x . ,(core:base-type 777)])) '())])
  (let ([state (core:state)]) (assert (eq? state (core:type>= type (core:base-type 777) state))))
  (let ([state (core:state)]) (assert (eq? state (core:type>= (core:base-type 777) type state)))))

(let ([id '#:type])
  (let ([t0 (core:nominal-type id #f (vector (core:base-type 777)))]
        [t1 (core:nominal-type id #f (vector the-type-number))])
    (let ([state (core:state)]) (assert (eq? state (core:type>= t0 t1 state))))))

(let ([id '#:type])
  (let ([t0 (core:nominal-type id (vector the-type-number) #f)]
        [t1 (core:nominal-type id (vector (core:base-type 777)) #f)])
  (let ([state (core:state)]) (assert (eq? state (core:type>= t0 t1 state))))))

(assert (not (core:type>= (core:nominal-type '#:type #f #f) (type 777))))
(assert (not (core:type>= (core:nominal-type '#:type string? #f) (type 777))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (core:nominal-type '#:type string? #f) (type "yo") state))))

(let ([x '#:x] [state (core:state)])
  (let ([result (core:type>= x (type #\a) state)])
    (assert (core:state? result))
    (assert (not (eq? result state)))
    (let ([result (core:lookup-state x result)])
      (assert (core:base-type? result))
      (assert (equal? (core:base-type-value result)
                      #\a)))))

(let ([x '#:x] [state (core:state)])
  (let ([result (core:type>= (type "huey dewey louie") x state)])
    (assert (core:state? result))
    (assert (not (eq? result state)))
    (let ([result (core:lookup-state x result)])
      (assert (core:base-type? result))
      (assert (equal? (core:base-type-value result)
                      "huey dewey louie")))))

(let ([x '#:x] [state (core:state)])
  (let ([result (core:type>= x (type #\a) state)])
    (assert (core:state? result))
    (assert (not (eq? result state)))
    (let ([result (core:lookup-state x result)])
      (assert (core:base-type? result))
      (assert (equal? (core:base-type-value result)
                      #\a)))))

(let ([state (core:state)]) (assert (eq? state (core:type>= 'x 'x state))))

(let ([x '#:x] [y '#:y] [state (core:state)])
  (let ([result (core:type>= x y state)])
    (assert (core:state? result))
    (assert (not (eq? result state)))
    (assert (equal? (core:lookup-state x result) y))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= x z <>))])
    (assert (core:state? result))
    (assert (equal? (core:lookup-state x result) z))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= x z <>)
                    (core:type>= z (type 4) <>))])
    (assert (core:state? result))
    (assert (equal? (core:lookup-state x result) (type 4)))
    (assert (equal? (core:lookup-state y result) (type 4)))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= x z <>)
                    (core:type>= x (type 4) <>))])
    (assert (core:state? result))
    (assert (equal? (core:lookup-state x result) (type 4)))
    (assert (equal? (core:lookup-state y result) (type 4)))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= x z <>)
                    (core:type>= (type 4) x <>))])
    (assert (core:state? result))
    (assert (equal? (core:lookup-state x result) (type 4)))
    (assert (equal? (core:lookup-state y result) (type 4)))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= x z <>)
                    (core:type>= (type 4) x <>)
                    (core:type>= y z <>))])
    (assert (core:state? result))
    (assert (equal? (core:lookup-state x result) (type 4)))
    (assert (equal? (core:lookup-state y result) (type 4)))))

(let ([x '#:x] [y '#:y] [z '#:z])
  (let ([result (~> (core:type>= x y)
                    (core:type>= (type 5) z <>)
                    (core:type>= (type 4) x <>)
                    (core:type>= y z <>))])
    (assert (not result))))

(let ([state (core:state)]) (assert (eq? state (core:type>= (type 5) (type (for-all (a) 5)) state))))
(let* ([state (core:state)] [result (core:type>= (type 5) (type (for-all (a) a)) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(let* ([state (core:state)] [result (core:type>= (type (for-all (a) 3.14)) (type 3.14) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(assert (not (core:type>= (type (for-all (a) a)) (type 5))))
(let* ([state (core:state)] [result (core:type>= '#:x (type (for-all (a) a)) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(let* ([state (core:state)] [result (core:type>= (type (for-all (a) a)) '#:x state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))

(let ([state (core:state)]) (assert (eq? state (core:type>= (type (exists (a) 5)) (type 5) state))))
(let* ([state (core:state)] [result (core:type>= (type (exists (a) a)) (type 5) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(let* ([state (core:state)] [result (core:type>= (type 3.14) (type (exists (a) 3.14)) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(assert (not (core:type>= (type 5) (type (exists (a) a)))))
(let* ([state (core:state)] [result (core:type>= (type (exists (a) a)) '#:x state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))
(let* ([state (core:state)] [result (core:type>= '#:x (type (exists (a) a)) state)])
  (assert (core:state? result))
  (assert (not (eq? state result))))

(expect-syntax-error "unexpected type expression" ((pair number number) number number)
  (type ((pair number number) number number)))

(expect-syntax-error "expected (pair type type) but got" (pair number)
  (type (pair number)))

(assert (core:state? (core:type>= (type (pair number number)) (type (pair number number)) (core:state))))
(assert (core:state? (core:type>= (type (pair number number)) (type (pair 3 4)) (core:state))))
(assert (not (core:type>= (type (pair 3 4)) (type (pair number number)))))

(assert (not (core:type>= (type (pair 5 7)) (type (for-all (a) (pair a a))))))
(assert (core:state? (core:type>= (type (pair 3 3)) (type (for-all (a) (pair a a))) (core:state))))
(assert (core:state? (core:type>= (type (pair 8 9)) (type (for-all (a) (pair 8 a))) (core:state))))
(assert (core:state? (core:type>= (type (pair 1 0)) (type (for-all (a) (pair a 0))) (core:state))))
(assert (not (core:type>= (type (pair 2 1)) (type (for-all (a) (pair a 4))))))
(assert (not (core:type>= (type (pair 3 2)) (type (for-all (a) (pair 5 a))))))

(assert (core:state? (core:type>= (type (lambda (1 2) 3)) (type (lambda (1 2) 3)) (core:state))))
(assert (core:state? (core:type>= (type (lambda (1 4) number)) (type (lambda (1 number) 9)) (core:state))))
(assert (core:state? (core:type>= (type (lambda (1 4) number)) (type (lambda (number number) 9)) (core:state))))
(assert (not (core:type>= (type (lambda (2 4) number)) (type (lambda (1 number) 9)))))

(assert (not (core:type>= (type (lambda (1 2) 3)) (type (for-all (a) (lambda (a a) 3))))))

(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (1) 3)) (type (lambda (number number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (2) number)) (type (lambda (number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (number 2 ..) 3)) (type (lambda (number number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (number number ..) 3)) (type (lambda (number number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (number 6) 3)) (type (lambda (number number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda (number 6 4 number number 1 1) 3)) (type (lambda (number number ..) 3)) state))))
(let ([state (core:state)]) (assert (eq? state (core:type>= (type (lambda () number)) (type (lambda (number ..) 3)) state))))

(assert (not (core:type>= (type (lambda (number) number)) (type (lambda () 3)))))
(assert (not (core:type>= (type (lambda () number)) (type (lambda (number) 3)))))
(assert (not (core:type>= (type (lambda (number ..) number)) (type (lambda (number) 3)))))
(assert (not (core:type>= (type (lambda (2 ..) number)) (type (lambda () 3)))))

(assert (not (core:type>= (core:nominal-type '#:type #f #f) (type (lambda (1337) number)))))
(assert (not (core:type>= (type (lambda (1337) number)) (core:nominal-type '#:type #f #f))))

(expect-syntax-error "expected (case-lambda clause clause clause ...) but got" (case-lambda 1337)
  (compile-type-expression
    #'(case-lambda
        1337)
    base-environment))

(expect-syntax-error "expected case-lambda clause to be [(type ...) type] or [(type ... type ..) type] but got" 1337
  (type (case-lambda
          1337
          number)))

(expect-syntax-error "redundant clause" [(1337) 1337]
  (type (case-lambda
          [(number) number]
          [(1337) 1337])))

(expect-syntax-error "redundant clause" [(1337) 1337]
  (type (case-lambda
          [(1337 ..) number]
          [(1337) 1337])))

(expect-syntax-error "redundant clause" [(1337 1337 1337) 1337]
  (type (case-lambda
          [(1337 ..) number]
          [(1337 1337 1337) 1337])))

(expect-syntax-error "redundant clause" [(1337 ..) number]
  (type (case-lambda
          [(1337) 1337]
          [(1337 ..) number]
          [(1337 ..) number])))

(expect-syntax-error "redundant clause" [() number]
  (type (case-lambda
          [(1337) 1337]
          [(1337 ..) number]
          [() number])))

(assert (core:case-procedure-type?
          (type (case-lambda
                  [(number) number]
                  [(1337 ..) 1337]))))

(assert (not (core:type>=
                (type (case-lambda
                        [(number) number]
                        [(1337 ..) 1337]))
                (type (lambda (1337 ..) 1337)))))

(assert (not (core:type>=
                (type (case-lambda
                        [(1337) number]
                        [(1337 ..) 1337]))
                (type (lambda (number ..) number)))))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (case-lambda
                      [(1337) number]
                      [(1337 ..) number]))
              (type (lambda (number ..) 1337))
              state)
            state)))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (lambda (1337) number))
              (type (case-lambda
                      [(number) 1337]
                      [(number ..) 1337]))
              state)
            state)))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (lambda (1337 1337 1337) number))
              (type (case-lambda
                      [(number) 1337]
                      [(number ..) 1337]))
              state)
            state)))

(assert (not (core:type>=
                (type (lambda (1337 1337 ..) number))
                (type (case-lambda
                        [(number) 1337]
                        [(number number) 1337])))))

(assert (not (core:type>=
                (type (lambda (1337 1337 ..) number))
                (type (case-lambda
                        [() 1337]
                        [(number number) 1337])))))

(assert (not (core:type>=
                (type (lambda (1337 1337 ..) number))
                (type (case-lambda
                        [(number number number ..) 1337]
                        [() 1337])))))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (lambda (1337 1337 1337) number))
              (type (case-lambda
                      [(number number number ..) 1337]
                      [() 1337]))
              state)
            state)))

(assert (not (core:type>=
                (type (lambda (1337) number))
                (type (case-lambda
                        [(number number number ..) 1337]
                        [() 1337])))))

(assert (not (core:type>=
                (type (lambda (1337) number))
                (type (case-lambda
                        [(number number number) 1337]
                        [() 1337])))))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (lambda (1337) number))
              (type (case-lambda
                      [(number number number ..) 1337]
                      [(number ..) 1337]))
              state)
            state)))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (case-lambda
                      [(1337 1337 1337 ..) number]
                      [(1337 ..) number]))
              (type (case-lambda
                      [(number number number ..) 1337]
                      [(number ..) 1337]))
              state)
            state)))

(let ([state (core:state)])
  (assert (eq?
            (core:type>=
              (type (case-lambda
                      [(1337 1337 ..) number]
                      [(1337 ..) number]))
              (type (case-lambda
                      [(number number number ..) 1337]
                      [(number ..) 1337]))
              state)
            state)))

(assert (not (core:type>=
                (type (case-lambda
                        [(1337 1337 1337 ..) number]
                        [(1337 ..) number]))
                (type (case-lambda
                        [(number number number ..) 1337]
                        [(number) 1337])))))

(let ([state (core:state)])
  (let ([result (core:type>=
                  (type (case-lambda
                          [(7.9) 7.9]
                          [(7.9 ..) 7.9]))
                  (type (for-all (a)
                          (case-lambda
                            [(a a) 1]
                            [(a ..) a])))
                  state)])
    (assert (core:state? result))
    (assert (not (eq? result state)))))

(assert (not (core:type>=
                (type (case-lambda
                        [(7.9) 3.14]
                        [(7.9 ..) 7.9]))
                (type (for-all (a)
                        (case-lambda
                          [(a a) 1]
                          [(a ..) a]))))))

(assert (core:state?
          (core:type>=
            (type (for-all (a) (lambda ((for-all (r) (lambda (r) a))) a)))
            (type (for-all (k) (lambda ((for-all (u) (lambda (u) k))) k))))))

(assert (core:state?
          (core:type>=
            (type (for-all (a) (lambda ((for-all (r) (lambda (r) a))) a)))
            (type (for-all (k) (lambda ((lambda (number) k)) k))))))

(assert (core:state?
          (core:type>=
            (type (for-all (a) (lambda ((for-all (r) (lambda (r r) a))) a)))
            (type (for-all (k) (lambda ((lambda (k k) k)) k))))))

(assert (not
          (core:type>=
            (type (for-all (a) (lambda ((lambda (a a) a)) a)))
            (type (for-all (k) (lambda ((for-all (r) (lambda (r r) k))) k))))))

(assert (core:state?
          (core:type>=
            (type (lambda ((for-all (r) (lambda (r) r)) (for-all (u) (lambda (u) u))) 42))
            (type (for-all (x) (lambda (x x) 42))))))

(assert (core:state?
          (core:type>=
            (type (lambda ((lambda (5) 5) (for-all (u) (lambda (u) u))) 42))
            (type (for-all (x) (lambda (x x) 42))))))

(assert (not
          (core:type>=
            (type (lambda ((for-all (u) (lambda (u) u)) (lambda (5) 5)) 42))
            (type (for-all (x) (lambda (x x) 42))))))

(assert (core:state?
          (core:type>=
            (type (exists (a) (pair (pair a 4) (pair a (pair 5 4)))))
            (type (for-all (x) (pair x (pair 5 x)))))))

(assert (not
          (core:type>=
            (type (exists (a) (pair (pair a 4) (pair a (pair 6 4)))))
            (type (for-all (x) (pair x (pair 5 x)))))))

(expect-syntax-error "expected (or type type type ...) but got" (or)
  (type (or)))

; (let ([state (core:state)]) (assert (eq? state (core:type>= (type (or 1 2 3 4)) (type 3) state))))
; (let ([state (core:state)]) (assert (eq? state (core:type>= (type (or 1 2 3 4)) (type (or 3 2)) state))))
; (assert (not (core:type>= (type (or 1 2 3 4)) (type 7))))
; (assert (not (core:type>= (type (or 1 2 3 4)) (type (or 3 2 5)))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or 3 2 5)) (or 3 2 5)))
;             (type (for-all (a) (lambda ((or 1 2 a 4)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or 3 2 5)) (or 5 7 3 2)))
;             (type (for-all (a) (lambda ((or 1 2 a 4)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or (pair 2 5) 2 (pair 4 5))) 5))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) (pair 2 a) 4)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 5))) (or 5 7)))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) (pair 2 a) 4)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 5))) (or 7 5)))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) (pair 2 a) 4) (pair 3 a)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 5))) (or 2 7 4 5)))
;             (type (for-all (a) (lambda ((or 1 2 (pair a a) (pair 2 a) 4) (pair 3 a)) a))))))

; (assert (not
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 5))) (or 2 7 4)))
;             (type (for-all (a) (lambda ((or 1 2 (pair a a) (pair 2 a) 4) (pair 3 a)) a))))))

; (assert (not
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 5))) 7))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) (pair 2 a) 4)) a))))))

; (assert (not
;           (core:type>=
;             (type (lambda ((or (pair 2 5) 2 (pair 4 5))) 5))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) 4)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or (pair 2 7) 2 (pair 4 (or 5 8)) (pair 4 5))) (or 7 5 8)))
;             (type (for-all (a) (lambda ((or 1 2 (pair 4 a) (pair 2 a) 4) (pair 3 a)) a))))))

; (assert (core:state?
;           (core:type>=
;             (type (lambda ((or 3 2 5) (or 2 3)) (or 3 2 5)))
;             (type (for-all (a) (lambda ((or 1 2 a 4) a) a))))))

; (assert (not
;           (core:type>=
;             (type (lambda ((or 3 2 5)) (or 3 2)))
;             (type (for-all (a) (lambda ((or 1 2 a 4)) a))))))
