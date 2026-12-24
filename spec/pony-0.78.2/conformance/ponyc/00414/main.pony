class C
  fun c() => None
actor Main
  new create(env: Env) =>
    foo[C](C)
  fun foo[A: C #any](x: A) =>
    iftype A <: C box then
      None
    else
      x.c()
    end