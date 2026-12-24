actor Main
  new create(env: Env) =>
    let outer = {() =>
      let inner = {[A](x: A) =>
        iftype A <: (A | None) then None end}
      inner[U8](0)}
    outer()