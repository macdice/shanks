class C
  fun ref mutate() => None
actor Main
  new create(env: Env) =>
    foo[C](C)
  fun foo[A: C](x: A) =>
    x.mutate()