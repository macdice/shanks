class Foo[A]
  new create(field: A = 0) =>
    None

class Bar
  new create() =>
    let foo = Foo[U16]()