trait Tr
actor Main
  new create(env: Env) =>
    let f = {[A](x: A) =>
      iftype A <: (A & Tr) then None end}
    f[U8](0)