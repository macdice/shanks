class Foo[T: Any #alias]
  let _t: T
  new create(t': T) => _t = consume t'
  fun box get(): T^ =>
    recover _t end
