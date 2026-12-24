interface HasBare
  fun @bare_fun(): U32
class Foo[A: HasBare val]
  fun apply(x: A) =>
    let f = x~bare_fun()