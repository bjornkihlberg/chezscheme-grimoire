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
      (load-program (format #f "./tests/~a" (car test-file/tested-files)) interpret)
      (for-each
        (lambda (so/n)
          (let ([source-object (car so/n)]
                [evaluation-count (cdr so/n)])
            (define so-path (source-file-descriptor-path (source-object-sfd source-object)))
            (when (member so-path (cdr test-file/tested-files))
              (when (zero? evaluation-count)
                (let-values  ([(#:file start-line start-column) (locate-source-object-source source-object #t #t)]
                              [(#:file end-line end-column) (locate-source-object-source source-object #f #t)])
                  (format #t "\x1b;[30mmissing test coverage in ./~a at ~s ~s ~s ~s\x1b;[0m\n" so-path start-line start-column end-line end-column))))))
        (profile-dump))
      (display (format #f " \x1b;[32m✓\x1b;[0m ~a\n" (car test-file/tested-files))))
    test-suite)

  (display "\n\x1b;[32mAll tests passed!\x1b;[0m\n"))
