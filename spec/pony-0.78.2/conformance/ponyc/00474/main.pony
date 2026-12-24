class Foo
  fun f() =>
    let x = "hi"
    object
      fun apply(): String => x
    end