primitive Foo
  fun bar(x: U32): U32 => x
class Bar
class Baz
actor Main
  new create(env: Env) =>
    let b: (Bar | Baz) = Bar
    match b
    | let _: Bar => 1
    else
      Foo.bar(true)
    end