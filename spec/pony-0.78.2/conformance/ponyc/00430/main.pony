actor Main
  new create(env: Env) =>
    foo[U8](0)
  fun foo[A](x: A) =>
    iftype A <: (A | None) then None end