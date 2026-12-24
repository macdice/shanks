actor Ping
  new create() => None
  be ping() => None
class Holder
  let _p: Ping
  new create(p: Ping) => _p = p
  fun get(): Ping => _p
class Generic[A]
  let _h: Holder
  new create(h: Holder) => _h = h
  fun send_msg() =>
    _h.get().ping()
class Foo
  let _g: Generic[U32]
  new create(h: Holder) => _g = Generic[U32](h)
  fun _final() =>
    _g.send_msg()