interface Describable[A: Any val]
  fun describe(): None
  fun describe(): None iftype A <: Stringable val
class Container[A: Any val]
  fun describe(): None => None
actor Main
  new create(env: Env) =>
    let c: Describable[U32] = Container[U32]