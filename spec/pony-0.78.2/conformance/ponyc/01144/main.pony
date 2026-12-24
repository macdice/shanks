class Foo[A: Any val]
  let _a: A
  new create(a: A) => _a = a
class Bar[B: Any val]
  fun apply(b: B) =>
    let mk = Foo[B]~create(b)
    let v: Foo[B] ref = mk()