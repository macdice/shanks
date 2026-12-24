trait T
class C is T
  fun tag c() => None
actor Main
  new create(env: Env) =>
    foo[C](C)
  fun foo[A: T](x: A) =>
    iftype A <: C then
      None
    else
      x.c()
    end