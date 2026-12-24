class C
  fun tag c() => None
actor Main
  new create(env: Env) =>
    foo[C](C)
  fun foo[A](x: A) =>
    iftype A <: C then
      x.c()
    end