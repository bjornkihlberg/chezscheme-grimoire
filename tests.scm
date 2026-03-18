#!chezscheme

(import (chezscheme))

(define test-suite
  '(["match.spec.scm" "match.sls"]
    ["monad.spec.scm" "monad.sls"]
    ["stream.spec.scm"]
    ["amb.spec.scm"]
    ["propagator.spec.scm"]
    ["unification.spec.scm"]
    ["language.types.spec.scm"]))

(compile-profile #t)

(guard (e [(string? e)
            (display "\x1b;[30m")
            (display e)
            (display "\x1b;[0m")
            (newline)]

          [(warning? e)
            (display "\x1b;[33m")
            (display-condition e)
            (display "\x1b;[0m")
            (newline)]

          [else
            (display "\x1b;[31m")
            (display-condition e)
            (display "\x1b;[0m")
            (newline)])

  (display "\x1b;[32mRunning tests ...\x1b;[0m\n")

  (for-each
    (lambda (test-file/tested-files)
      (profile-clear)
      (profile-release-counters)
      (load-program (format #f "./tests/~a" (car test-file/tested-files)))
      (for-each
        (lambda (n/file/bfp/efp/line/char)
          (let ([file (list-ref n/file/bfp/efp/line/char 1)])
            (when (member file (cdr test-file/tested-files))
              (when (zero? (list-ref n/file/bfp/efp/line/char 0))
                (format #t "\x1b;[30mmissing test coverage in ./~a at ~s,~s\x1b;[0m\n"
                  file
                  (list-ref n/file/bfp/efp/line/char 4)
                  (list-ref n/file/bfp/efp/line/char 5))))))
        (profile-dump-list))
      (display (format #f " \x1b;[32m✓\x1b;[0m ~a\n" (car test-file/tested-files))))
    test-suite)

  (display "\n\x1b;[32mAll tests passed!\x1b;[0m\n"))
