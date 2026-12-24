actor Main
  new create(env: Env) =>
    let o = object
      fun foo[A](x: A) =>
        iftype A <: (A | None) then None end
    end
    o.foo[U8](0)