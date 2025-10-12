# library `(propagator)`

Based on the paper [The Art of the Propagator](https://dspace.mit.edu/handle/1721.1/44215).

Allows creation of propagator networks of cells which can notify each other of internal changes.

> 💡 Interops with the `(amb)` library to allow resetting state when backtracking.

## procedure `cell`

Constructs a cell.

- `(cell initial-state reducer)`

  A cell contains an initial state and a reducing procedure. `reducer` accepts two arguments, a message and the cells current state. `reducer` should return two values; a value which if `#f` the cell's state is not updated, else it is updated with the second value and the watchers are invoked.

### Example

```scheme
(define my-cell
  (cell #f
    (lambda (message state)
      (if state
          (values #f message)
          (values #t message)))))

(format #t "my-cell: ~s\n" (cell-state my-cell))

(cell-message! my-cell 44)

(format #t "my-cell: ~s\n" (cell-state my-cell))

(cell-message! my-cell 55)

(format #t "my-cell: ~s\n" (cell-state my-cell))
```
```
my-cell: #f
my-cell: 44
my-cell: 44
```

## procedure `cell?`

Predicate to determine if a given object is a propagator cell.

- `(cell? object)`

## procedure `cell-state`

Retrieves the internal state of a given cell.

- `(cell-state cell)`

## procedure `observe`

Equivalent to `cell-state` when applied on a cell, otherwise it is equivalent to the identity function.

- `(observe object)`

### Example

```scheme
(define my-cell
  (cell #f
    (lambda (message state)
      (if state
          (values #f message)
          (values #t message)))))

(cell-message! my-cell 42)

(format #t "my-cell: ~s\n" (observe my-cell))
(format #t "my-cell: ~s\n" (observe 99))
```
```
my-cell: 42
my-cell: 99
```

## procedure `cell-message!`

Send a message to a cell, causing it to run its reducer and potentially update its state and notify its watchers.

- `(cell-message! cell message)`

## procedure `cell-set!`

Tell a cell to set its state, causing it to register a rewind procedure if it hasn't already with the nearest backtrack point and notify its watchers.

- `(cell-set! cell state)`

## procedure `cell-watch!`

Register a watcher with a cell. A watcher is a procedure which accepts one argument. When a cell's state changes, it invokes its watchers in order with the its current state. Be aware of this when a watcher causes another cell to cause an update in the first cell. A watcher could be invoked with an old state. Explicitly call `cell-state` in a watcher if you want to only act on the new state.

- `(cell-watch! cell watcher)`

### Example

```scheme
(define (sm message state)
  (and (not state) message))

(define c0 (cell #f sm))
(define c1 (cell #f sm))

(cell-watch! c0 (lambda (data) (cell-message! c1 (add1 data))))
(cell-watch! c1 (lambda (data) (cell-message! c0 (sub1 data))))

(define x (amb 3 8 #f))

(when x
  (format #t "c0 a: ~s\n" c0)
  (format #t "c1 b: ~s\n" c1)
  (cell-message! c0 (+ x 8))
  (format #t "c0 c: ~s\n" c0)
  (format #t "c1 d: ~s\n" c1)
  (display "---\n")
  (amb))
```
```
c0 a: #f
c1 b: #f
c0 c: 11
c1 d: 12
---
c0 a: #f
c1 b: #f
c0 c: 16
c1 d: 17
---
```
