use @foo[None](x: Foo iso)
class Foo
  fun f() =>
    let x: Foo iso = Foo
    @foo(x)