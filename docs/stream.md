# library `(stream)`

## syntax `stream`

Constructs lazy streams. A stream can be determined to contain an item without evaluating that item. Once an item is evaluated, it is not evaluated again. Keep this in mind when constructing stream items with side effects.

### Example

```scheme
(stream 1 2 3)
; #<stream>
```

## syntax `stream-cons*`

Appends items lazily to a stream. The item expressions are not evaluated.

### Example

```scheme
(stream-cons* 1 2 3 (stream 4 5 6))
; #<stream>
```

## procedure `make-stream`

Low level procedure for constructing lazy streams from a given thunk. Be aware that this is unsafe. The thunk is expected to either return `'()` for an empty stream or `(cons thunk thunk)` for a non-empty stream where the car of the pair should evaluate to the head of the stream and the cdr of the pair should evaluate to the tail of the stream.

- `(make-stream thunk)`

## procedure `stream?`

Predicate to determine if a given object is a stream.

- `(stream? object)`

## procedure `stream-pair?`

Predicate to determine if a given stream contains at least one item. Does not force evaluation of the item itself.

- `(stream-pair? stream)`

## procedure `stream-null?`

Predicate to determine if a given stream is empty.

- `(stream-null? stream)`

## procedure `stream-head`

Retrieve the head of a given pair stream. The head item is evaluated.

- `(stream-head stream)`

## procedure `stream-tail`

Retrieve the tail of a given pair stream. The head item is not evaluated.

- `(stream-tail stream)`

## procedure `stream->list`

Convert a given stream to a list. All items in the stream is evaluated.

- `(stream->list stream)`

## procedure `stream-take`

Constructs a stream with a given amount of items from a given source stream. Does not cause any evaluation. When an item is evaluated in the constructed stream, the corresponding item is also evaluated in the source stream. If the source stream doesn't contain enough items, the constructed stream is effectively a copy.

- `(stream-take n stream)`
  ```scheme
  (stream->list (stream-take 3 (stream 1 2 3 4 5 6)))
  ; (1 2 3)
  ```
  ```scheme
  (stream->list (stream-take 3 (stream 1 2)))
  ; (1 2)
  ```

## procedure `stream-drop`

Constructs a stream where a given amount of items are dropped from a given source stream. If the source stream doesn't contain enough items, the empty stream is returned.

- `(stream-drop n stream)`
  ```scheme
  (stream->list (stream-drop 3 (stream 1 2 3 4 5 6)))
  ; (4 5 6)
  ```
  ```scheme
  (stream-null? (stream-drop 3 (stream 1 2)))
  ; #t
  ```

## procedure `stream-take-while`

Constructs a stream with the first items of a given source stream that passes a given predicate.

- `(stream-take-while predicate stream)`
  ```scheme
  (stream->list (stream-take-while even? (stream 2 4 6 1 8 3 5)))
  ; (2 4 6)
  ```

## procedure `stream-drop-while`

Constructs a stream without the first items of a given source stream that passes a given predicate.

- `(stream-drop-while predicate stream)`
  ```scheme
  (stream->list (stream-drop-while even? (stream 2 4 6 1 8 3 5)))
  ; (1 8 3 5)
  ```

## procedure `stream-map`

Constructs a stream with items from a given source stream mapped with a given mapping procedure. Does not evaluate items.

- `(stream-map f stream)`
  ```scheme
  (stream->list (stream-map add1 (stream 1 2 3)))
  ; (2 3 4)
  ```

## procedure `stream-filter`

Constructs a stream with all the items of a given source stream that passes a given predicate.

- `(stream-filter predicate stream)`
  ```scheme
  (stream->list (stream-filter even? (stream 2 4 6 1 8 3 5)))
  ; (2 4 6 8)
  ```

## procedure `stream-fold-left`

Constructs a value by recursively folding an accumulator procedure over a given stream.

- `(stream-fold-left accumulator initial stream)`
  ```scheme
  (stream-fold-left
    (lambda (acc x) (cons x acc))
    '()
    (stream 1 2 3 4 5))
  ; (5 4 3 2 1)
  ```

## procedure `stream-append`

Constructs a stream by appending given source streams.

- `(stream-append stream . streams)`
  ```scheme
  (stream->list
    (stream-append
      (stream 1 2)
      (stream 3)
      (stream 4 5 6)))
  ; (1 2 3 4 5 6)
  ```

## procedure `stream-join`

Constructs a stream by appending a given source stream of streams.

- `(stream-join stream)`
  ```scheme
  (stream->list
    (stream-join
      (stream
        (stream 1 2)
        (stream 3)
        (stream 4 5 6))))
  ; (1 2 3 4 5 6)
  ```

## procedure `stream-flat-map`

Constructs a stream by mapping a kleisli procedure over a given source stream and joins the results.

- `(stream-flat-map kleisli stream)`
  ```scheme
  (stream->list
    (stream-flat-map
      (lambda (x) (stream x x))
      (stream 1 2 3)))
  ; (1 1 2 2 3 3)
  ```

## procedure `stream-for-each`

Applies a procedure on items of a given stream.

- `(stream-for-each f stream)`
  ```scheme
  (stream-flat-map
    (lambda (x) (display x) (newline))
    (stream 1 2 3))
  ; prints: 1
  ; prints: 2
  ; prints: 3
  ```

## procedure `textual-input-port->stream`

Constructs a stream of characters from a textual input port.

- `(textual-input-port->stream textual-input-port)`
  ```scheme
  (stream->list
    (textual-input-port->stream
      (open-string-input-port "abc")))
  ; (#\a #\b #\c)
  ```

## procedure `binary-input-port->stream`

Constructs a stream of octets from a binary input port.

- `(binary-input-port->stream binary-input-port)`
  ```scheme
  (stream->list
    (binary-input-port->stream
      (open-bytevector-input-port
        #vu8(#xFF #x00 #x10))))
  ; (255 0 16)
  ```
