class Foo[T: Any #send]
  let _t: T
  new create(t': T) => _t = consume t'
  fun box check(): None =>
    recover
      _t
      None
    end
