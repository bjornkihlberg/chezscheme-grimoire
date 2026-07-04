#!chezscheme

(import (chezscheme)
        (json)
        (dbg))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'read-json))
            (assert (equal? (condition-message e)
                            "expected (or (string? input) (input-port? input)) but got ~s"))
            (assert (equal? (condition-irritants e)
                            '(123)))]
          [else (raise e)])
  (read-json 123))

(assert (equal? (read-json (open-string-input-port "null"))
                (json-null-representation)))

(assert (equal? (read-json (open-string-input-port "  \n \n \t\n  null"))
                (json-null-representation)))

(assert (eof-object? (read-json (open-string-input-port "  \n \n \t\n  "))))

(assert (equal? (read-json (open-string-input-port "  \n \n \t\n  true"))
                #t))

(assert (equal? (read-json (open-string-input-port "  \n \n \t\n  false"))
                #f))

(assert (equal? (read-json (open-string-input-port "  \n \n \t\n  \"false\""))
                "false"))

(assert (equal? (read-json (open-string-input-port (format "  \n \n \t\n  ~s" "fa\"l\\se/")))
                "fa\"l\\se/"))

(assert (equal? (read-json (open-string-input-port "  \n \n \t\n  \"fal\\/se\""))
                "fal/se"))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\b\""))) 0)
                #\backspace))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\f\""))) 0)
                #\page))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\n\""))) 0)
                #\newline))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\r\""))) 0)
                #\return))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\t\""))) 0)
                #\tab))

(assert (equal? (string-ref (read-json (open-string-input-port (format "  \n \n \t\n  \"\\u000C\""))) 0)
                #\x000C))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'read-json))
            (assert (equal? (condition-message e)
                            "unknown escape sequence \\~a"))
            (assert (equal? (condition-irritants e)
                            '(#\y)))]
          [else (raise e)])
  (read-json (open-string-input-port (format "  \n \n \t\n  \"\\y\""))))

(assert (equal? (read-json (open-string-input-port "123"))
                123))

(assert (equal? (read-json (open-string-input-port "123.45"))
                123.45))

(assert (equal? (read-json (open-string-input-port "123.0"))
                123))

(assert (equal? (read-json (open-string-input-port "123e3"))
                123000))

(assert (equal? (read-json (open-string-input-port "12.3e3"))
                12300))

(assert (equal? (read-json (open-string-input-port "123e-2"))
                1.23))

(assert (equal? (read-json (open-string-input-port "123.456e10"))
                1234560000000))

(guard (e [(and (who-condition? e) (eq? (condition-who e) 'read-json))
            (assert (equal? (condition-message e)
                            "illegal token ~a"))
            (assert (equal? (condition-irritants e)
                            '(#\])))]
          [else (raise e)])
  (read-json (open-string-input-port (format "  \n \n \t\n  ]"))))

(assert (equal? (read-json (open-string-input-port "[ \n ]"))
                '#()))

(assert (equal? (read-json (open-string-input-port "[ 123 ]"))
                '#(123)))

(assert (equal? (read-json "[ 1,2 ,[ 3,4,5, []]  ,  6 ]")
                '#(1 2 #(3 4 5 #()) 6)))

(assert (equal? (read-json (open-bytevector-input-port (string->utf8 "[ 1,2 ,[ 3,4,5, []]  ,  6 ]")))
                '#(1 2 #(3 4 5 #()) 6)))

(assert (equal? (read-json (open-string-input-port "{ \n }"))
                '()))

(assert (equal? (read-json (open-string-input-port "{ \"x\" : 1337 }"))
                '(["x" . 1337])))

(assert (equal? (read-json (open-string-input-port "{ \"x\" : 1337 \n \n  , \"y\":[1, 2, 3] }"))
                '(["y" . #(1 2 3)] ["x" . 1337])))
