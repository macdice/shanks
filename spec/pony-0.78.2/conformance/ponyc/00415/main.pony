trait T
class C is T
actor Main
  new create(env: Env) =>
    foo[C]()
  fun foo[A: T]() =>
    iftype C <: A then
      None
    end