type MyFoo is Foo ref
class Foo
  fun ref apply(x: Bool): Bool ? =>
    if x then error end
    let f: MyFoo = this
    f.apply(x)?