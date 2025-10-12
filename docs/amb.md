# library `(amb)`

## syntax `amb`

Returns an observed item and sets a backtrack point, which if invoked, returns the next observed item. If no more items exists, the next backtrack point is invoked or an `&amb` condition exception is raised.

### Examples

```scheme
(amb 1 2 3)
; 1
```

```scheme
(amb)
; Exception in amb: no solution found
```

```scheme
(let ([x (amb 1 2 3 4)])
  (unless (even? x) (amb))
  (* 100 x))
; 200
```

```scheme
(let ([x (amb 2 3 5)]
      [y (amb 7 11 13)])
  (unless (= (* x y) 35) (amb))
  (cons x y))
; (5 . 7)
```

## parameter `backtrack-point`

Low level control of backtrack point. Expects either `#f` or an arity 0 procedure.

`(backtrack-point #f)` works like Prologs `cut!` operator. Should probably not be used beyond that.

## parameter `amb-generation`

A counter which increments after a computation branches.

### Example

```scheme
(format #t "gen A: ~s\n" (amb-generation))
(define x (amb "huey" "dewey" #f))
(when x
  (format #t "gen B: ~s ~s\n" x (amb-generation))
  (let ([y (amb "foo" "bar")])
    (format #t "gen C: ~s ~s\n" y (amb-generation)))
  (amb))
```
```
gen A: 0
gen B: "huey" 1
gen C: "foo" 2
gen C: "bar" 2
gen B: "dewey" 1
gen C: "foo" 2
gen C: "bar" 2
```

> 💡 Useful for optimizing mechanisms that needs mutation to work. A mechanism could register a "rewind" procedure with the `backtrack-point` parameter to undo an effect that has happened after `amb`. If that mechanism keeps track of which generation it was last mutated in, it can omit setting an undo effect if it has already done so for the current generation.

## procedure `call/amb<-`

Procedural equivalent of `amb`.

- `(call/amb<- f)`
  `f` should be an arity 1 procedure which accepts an arbitrary arity procedure which when invoked, causes an observation of these arguments as values.
  #### Example:
  ```scheme
  (call/amb<- (lambda (observe) (for-each observe (iota 5))))
  ```
  is equivalent to
  ```scheme
  (amb 0 1 2 3 4)
  ```
  #### Example:
  ```scheme
  (define-values (x y z) (call/amb<- (lambda (observe) (observe 3 4 5))))
  ```
  is equivalent to
  ```scheme
  (define-values (x y z) (values 3 4 5))
  ```

## procedure `make-amb-condition`

Constructs an `&amb` condition object.

- `(make-amb-condition)`

## procedure `amb-condition?`

Predicate to determine if a given object is an `&amb` condition object.

- `(amb-condition? object)`
