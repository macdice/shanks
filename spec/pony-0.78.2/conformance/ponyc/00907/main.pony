class Foo
  fun apply() =>
    let x: (Foo iso | (Foo, Foo)) = recover
      let y: Foo = Foo
      let z: (Foo | (Foo, Foo)) = (y, y)
      z
    end