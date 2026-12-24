class Foo
  fun apply() =>
    let x: (Foo, Foo) = recover
      let y: Foo = Foo
      (y, y)
    end