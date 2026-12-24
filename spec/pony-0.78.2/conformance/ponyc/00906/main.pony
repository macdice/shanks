class Foo
  fun apply() =>
    let x: (Foo iso, Foo val) = recover
      let y: Foo = Foo
      let z: Foo box = Foo
      (y, z)
    end