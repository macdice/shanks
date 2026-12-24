class Foo
  fun apply() =>
    let x: (Foo iso, Foo iso) = recover
      let y: Foo = Foo
      (y, Foo)
    end