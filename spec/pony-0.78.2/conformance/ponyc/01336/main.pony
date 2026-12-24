actor Main
  new create(env: Env) =>
    let a: Array[U8] ref = Array[U8]
    foo[Array[U8] ref](a)
  fun foo[A: Array[U8] val](x: A) => None