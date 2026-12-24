class Foo
  fun f() =>
    let y = "hi"
    {()(x: String = y): String => x}