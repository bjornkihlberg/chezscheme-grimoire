# chezscheme-grimoire

My standard library for Chez Scheme

---

## Documentation

- library [`(match)`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/match.md#library-match)
  - syntax [`match`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/match.md#syntax-match)
- library [`(monad)`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/monad.md#library-monad)
  - syntax [`<-`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/monad.md#syntax--)
  - syntax [`monad`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/monad.md#syntax-monad)
- library [`(dbg)`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/dbg.md#library-dbg)
  - syntax [`dbg`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/dbg.md#syntax-dbg)
  - syntax [`todo`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/dbg.md#syntax-todo)
- library [`(stream)`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#library-stream)
  - syntax [`stream`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#syntax-stream)
  - syntax [`stream-cons*`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#syntax-stream-cons)
  - procedure [`make-stream`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-make-stream)
  - procedure [`stream?`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream)
  - procedure [`stream-pair?`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-pair)
  - procedure [`stream-null?`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-null)
  - procedure [`stream-head`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-head)
  - procedure [`stream-tail`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-tail)
  - procedure [`stream->list`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-list)
  - procedure [`stream-take`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-take)
  - procedure [`stream-drop`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-drop)
  - procedure [`stream-take-while`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-take-while)
  - procedure [`stream-drop-while`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-drop-while)
  - procedure [`stream-map`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-map)
  - procedure [`stream-filter`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-filter)
  - procedure [`stream-fold-left`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-fold-left)
  - procedure [`stream-append`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-append)
  - procedure [`stream-join`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-join)
  - procedure [`stream-flat-map`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-flat-map)
  - procedure [`stream-for-each`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-stream-for-each)
  - procedure [`textual-input-port->stream`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-textual-input-port-stream)
  - procedure [`binary-input-port->stream`](https://github.com/bjornkihlberg/chezscheme-grimoire/blob/main/docs/stream.md#procedure-binary-input-port-stream)
