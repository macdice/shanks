class Pair[A, B]
  new create() => None
  fun clone(): Pair[A, B]^ =>
    iftype (A, B) <: (Any val, Any val) then
      recover iso Pair[A, B].create() end
    else
      Pair[A, B].create()
    end
actor Main
  new create(env: Env) =>
    let p = Pair[String val, U32].create()
    p.clone()
