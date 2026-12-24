actor Main
  new create(env: Env) =>
    let a: Array[U8] tag = recover tag Array[U8] end
    foo[Array[U8] tag](a)
  fun foo[A: Array[U8] box](x: A) => None