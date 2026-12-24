trait Bar[A]
  fun bar(a: A) =>
    None
trait Foo is Bar // here also should be a type argument, like Bar[U8]
  fun foo() =>
    None
actor Main
  new create(env: Env) =>
    None