#!chezscheme

(import (chezscheme))

(define test-suite
  '(["hash-map.spec.scm" "hash-map.sls"]
    ["hash-set.spec.scm" "hash-set.sls"]
    ["match.spec.scm" "match.sls"]
    ["monad.spec.scm" "monad.sls"]
    ["stream.spec.scm" "stream.sls"]
    ["amb.spec.scm" "amb.sls"]
    ["propagator.spec.scm" "propagator.sls"]
    #; ["proofs.core.spec.scm" "proofs/core.sls"]
    ["unification.core.spec.scm" "unification/core.sls"]
    ["unification.types.spec.scm" "unification/types.sls"]
    ["unification.spec.scm" "unification.sls"]
    ["logic.spec.scm" "logic.sls"]
    ["synthesis.spec.scm" "synthesis.sls"]
    #; ["language.types.core.spec.scm" "language/types/core.sls"]))

(print-gensym 'pretty)

(compile-profile #t)

(debug-level 3)

(default-record-hash-procedure (lambda (r #:hash) (warningf 'tests "~s can't be hashed with equal-hash" r)))

(define (show-stack-trace c)
  (display "stack trace:\n")
  (let loop ([obj (inspect/object c)] [i 0])
    (assert (eq? (obj 'type) 'continuation))
    (when (and (<= i 5) (> (obj 'depth) 1))
      (cond [(obj 'source-object) =>
              (lambda (so)
                (unless (equal? (source-file-descriptor-path (source-object-sfd so)) "tests.scm")
                  (let-values  ([(file line char) (locate-source (source-object-sfd so) (source-object-bfp so) #t)])
                    (printf " ~s: ~a on line ~s, character ~s\n" i file line char))
                  (loop (obj 'link) (add1 i))))]
            [else (loop (obj 'link) i)]))))

(guard (e [(warning? e)
            (display "\x1b;[33m")
            (display-condition e)
            (newline)

            (when (continuation-condition? e)
              (show-stack-trace (condition-continuation e)))
            (display "\x1b;[0m")]

          [else
            (display "\x1b;[31m")
            (display-condition e)
            (newline)

            (when (continuation-condition? e)
              (show-stack-trace (condition-continuation e)))
            (display "\x1b;[0m")])

  (display "\x1b;[32mRunning tests ...\x1b;[0m\n")

  (for-each
    (lambda (test-file/tested-files)
      (profile-clear)
      (profile-release-counters)
      (let ([t0 (current-time 'time-process)])
        (load-program (format #f "./tests/~a" (car test-file/tested-files)))
        (let*  ([dt (time-difference (current-time 'time-process) t0)]
                [dt (+ (time-second dt) (/ (time-nanosecond dt) 1.0e9))])
          (let ([dump (profile-dump-list)])
            (for-each
              (lambda (n/file/bfp/efp/line/char)
                (let ([file (list-ref n/file/bfp/efp/line/char 1)])
                  (when (member file (cdr test-file/tested-files))
                    (when (zero? (list-ref n/file/bfp/efp/line/char 0))
                      (let ([bfp (list-ref n/file/bfp/efp/line/char 2)]
                            [efp (list-ref n/file/bfp/efp/line/char 3)])
                        (unless (exists (lambda (dump)
                                          (and
                                            (zero? (list-ref dump 0))
                                            (equal? file (list-ref dump 1))
                                            (< (list-ref dump 2) bfp)
                                            (> (list-ref dump 3) efp)))
                                        dump)
                          (let ([sfd (call-with-port
                                      (open-file-input-port file)
                                      (lambda (bip) (make-source-file-descriptor file bip)))])
                            (let-values ([(#:file eline echar) (locate-source sfd efp #f)])
                              (format #t "\x1b;[30mmissing test coverage in ./~a at ~s,~s,~s,~s\x1b;[0m\n"
                                file
                                (list-ref n/file/bfp/efp/line/char 4)
                                (list-ref n/file/bfp/efp/line/char 5)
                                eline
                                echar)))))))))
              dump))
          (display (format #f " \x1b;[32m✓\x1b;[0m ~,3fs - ~a\n" dt (car test-file/tested-files))))))
    test-suite)

  (display "\n\x1b;[32mAll tests passed!\x1b;[0m\n"))
