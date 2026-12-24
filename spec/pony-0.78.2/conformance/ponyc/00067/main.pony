class Foo
  fun alias[X](x: X!) : X^ =>
    let y : ref->X = consume x
    consume y
