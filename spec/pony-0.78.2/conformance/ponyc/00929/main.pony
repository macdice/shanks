class Foo[T: Any #share]
  let _t: T
  new create(t': T) => _t = consume t'
  fun box get(): T^ =>
    recover _t end
