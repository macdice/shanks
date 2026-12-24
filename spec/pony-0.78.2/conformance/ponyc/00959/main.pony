type R is (None | Array[R])
class Holder
  fun ref take(x: R): None => None
actor Main
  new create(env: Env) =>
    let h: Holder iso = recover iso Holder end
    h.take(None)
    consume h