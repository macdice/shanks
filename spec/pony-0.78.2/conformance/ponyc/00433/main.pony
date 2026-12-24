actor Main
  new create(env: Env) =>
    let f = {[A, B](x: A, y: B) =>
      iftype (A, B) <: ((A | None), B) then None end}
    f[U8, U8](0, 0)