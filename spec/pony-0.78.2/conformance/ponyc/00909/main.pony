class Foo
  fun apply() =>
    let x: (Foo iso | (Foo iso, Foo iso)) = recover
      let y: Foo = Foo
      let z: (Foo | (Foo, Foo)) = (y, y)
      z
    end