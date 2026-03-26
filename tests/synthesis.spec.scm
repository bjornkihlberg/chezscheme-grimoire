#!chezscheme

(import (chezscheme)
        (synthesis)
        (stream)
        (dbg))

(guard (e [(and (assertion-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected (annotation? expression) but got ~s"))
            (assert (equal? (condition-irritants e)
                            '(x)))]
          [else (raise e)])
  (synthesizer 'x (stream))
  (assert #f))

(guard (e [(and (assertion-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected (stream? generators) but got ~s"))
            (assert (equal? (condition-irritants e)
                            '(())))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'x) '())
  (assert #f))

(let ([e (syntax->annotation #'#:x)])
  (assert (equal? (stream->list (synthesizer e (stream))) (list e))))

(let ([e (syntax->annotation #'2)])
  (assert (equal? (stream->list (synthesizer e (stream))) (list e))))

(assert (stream-null? (synthesizer (syntax->annotation #'#(a)) (stream))))

(let ([e (syntax->annotation #'#(a))]
      [env (stream (lambda (#:type) (stream 1 2 3)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '(1 2 3))))

(let ([e (syntax->annotation #'#(a b c))]
      [env (stream (lambda (#:type) (stream 1 2 3)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '(1 2 3))))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "only identifiers allowed"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            "vector"))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'#("vector" 4 int)) (stream))
  (assert #f))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected one or more elements but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            '#()))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'#()) (stream))
  (assert #f))

(let ([e (syntax->annotation #'(if #(a b c) #(a d e) huey))]
      [env (stream (lambda (#:type) (stream 1 2)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '((if 1 1 huey)
                    (if 1 2 huey)
                    (if 2 1 huey)
                    (if 2 2 huey)))))

(let ([e (syntax->annotation #'(f #(a b c) #(a d e) huey))]
      [env (stream (lambda (#:type) (stream 1 2)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '((f 1 1 huey)
                    (f 1 2 huey)
                    (f 2 1 huey)
                    (f 2 2 huey)))))

(let ([e (syntax->annotation #'(lambda ([x #(a)] [y #(a b)] [z #(b)]) #(a)))]
      [env (stream (lambda (#:type) (stream 1 2)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '((lambda (x y z) x)
                    (lambda (x y z) y)
                    (lambda (x y z) 1)
                    (lambda (x y z) 2)))))

(let ([e (syntax->annotation #'(lambda ([x #(a)] [y #(a b)] [z #(b)]) #(a b)))]
      [env (stream (lambda (#:type) (stream 1 2)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '((lambda (x y z) y)
                    (lambda (x y z) 1)
                    (lambda (x y z) 2)))))

(let ([e (syntax->annotation #'(lambda ([x #(a)] [y #(a b)] [z #(b)]) #(b)))]
      [env (stream (lambda (#:type) (stream 1 2)))])
  (assert (equal? (map annotation-stripped (stream->list (synthesizer e env)))
                  '((lambda (x y z) z)
                    (lambda (x y z) 1)
                    (lambda (x y z) 2)))))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected unique identifiers but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            'x))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'(lambda (x [x #(list int)]) x)) (stream))
  (assert #f))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected unique identifiers but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            'x))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'(lambda ([x #(list int)] x) x)) (stream))
  (assert #f))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected symbol? but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            5))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'(lambda ([x #(5 list int)] y) x)) (stream))
  (assert #f))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected #(t t* ...) but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            '(5 list int)))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'(lambda ([x (5 list int)] y) x)) (stream))
  (assert #f))

(guard (e [(and (syntax-violation? e) (eq? (condition-who e) 'synthesizer))
            (assert (string=? (condition-message e)
                              "expected (lambda (arg* ...) body body* ...) but got"))
            (assert (equal? (syntax->datum (syntax-violation-form e))
                            '(lambda x x)))]
          [else (raise e)])
  (synthesizer (syntax->annotation #'(lambda x x)) (stream))
  (assert #f))
