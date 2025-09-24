# library `(dbg)`

## syntax `dbg`

### Examples

#### debugging in the REPL

```scheme
(begin (dbg "Huey")
       (dbg "Dewey")
       (dbg "Louie"))
; dbg: "Huey"
; dbg: "Dewey"
; dbg: "Louie"
; "Louie"
```

```scheme
(dbg (+ (dbg 2) (dbg 3)))
; dbg: 3
; dbg: 2
; dbg: 5
; 5
```

#### debugging in source files

```scheme
(dbg (+ (dbg 2) (dbg 3)))
; dbg in "main.scm" on line 1, character 22: 3
; dbg in "main.scm" on line 1, character 14: 2
; dbg in "main.scm" on line 1, character 6: 5
; 5
```

> 💡 When something like `"main.scm" on line 1, character 22` is printed to the Visual Studio Code embedded console, it forms a link which can be ctrl+mouse clicked to take you directly to the source location of the debugged expression

![Image](https://github.com/user-attachments/assets/0cc14efb-3a6a-4825-b204-72ab502e548e)

*Note the evaluation order of `let` bindings!* 😎

## syntax `todo`

Useful for implementation holes in code.

### Example

```scheme
todo
; Exception in todo: reached in "main.scm" on line 6, character 1
```
Also prints `todo found in "main.scm" on line 6, character 1` at compile time.
