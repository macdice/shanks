class C
  fun foo[A: (B | None), B: (A | None)]() =>
    None
actor Main
  new create(env: Env) => None