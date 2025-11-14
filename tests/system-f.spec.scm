#!chezscheme

(import (chezscheme)
        (system-f)
        (dbg))

(assert (not (equal? (make-existential #f) (make-existential #f))))
(assert (not (equal? (make-existential 'x) (make-existential 'x))))

(let ([x (make-existential 'x)])
  (assert (equal? x x)))

(assert (string=? (format "~s" (make-existential 'a)) "#[∃ a]"))
(assert (string=? (format "~s" (make-existential #f)) "#∃"))

(define (make-so) (make-source-object (source-file-descriptor "program.scm" (random 12345)) (random 100) (+ 100 (random 100))))

(let* ([so (make-so)] [lit (make-literal so 3)])
  (assert (ast? lit))
  (assert (eq? (ast-source-object lit) so))
  (assert (literal? lit))
  (assert (equal? (literal-value lit) 3))
  (assert (string=? (format "~s" lit) "#[literal 3]"))
  (assert (equal? lit lit))
  (assert (equal? lit (make-literal so 3)))
  (assert (equal?
            (make-literal (make-source-object (source-file-descriptor "program.scm" 0) 1 2) 3)
            (make-literal (make-source-object (source-file-descriptor "program.scm" 0) 1 2) 3)))
  (assert (not
            (equal?
              (make-literal (make-source-object (source-file-descriptor "program.scm" 0) 1 2) 3)
              (make-literal (make-source-object (source-file-descriptor "program.scm" 0) 1 3) 3)))))
