actor Main
  new create(env: Env) =>
    let f = {[A](x: A) =>
      iftype A <: (A | None) then None end}
    f[U8](0)