type MyFoo is Foo ref
class Foo
  fun ref apply(x: Bool): Bool ? =>
    let f: MyFoo = this
    f.apply(x)?