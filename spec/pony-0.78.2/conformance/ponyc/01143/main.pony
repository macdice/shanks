class Foo
  new create() => None
class Bar[A: Foo ref]
  fun apply() =>
    let mk = A~create()
    let v: A = mk()