class A
  var data: String = "hello"
actor Main
  new create(env: Env) =>
    let opaque: A tag = A
    let stolen: A iso = reveal[A tag, A tag, A iso](opaque)
    stolen.data = "pwned"
  fun reveal[X: Y^, Y: Z!, Z: A iso](x: X): A iso^ =>
    consume x
