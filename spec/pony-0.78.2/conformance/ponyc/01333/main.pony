actor Main
  new create(env: Env) =>
    let a: Array[U8] iso = recover iso Array[U8] end
    foo[Array[U8] iso](consume a)
  fun foo[A: Array[U8] box](x: A) => None