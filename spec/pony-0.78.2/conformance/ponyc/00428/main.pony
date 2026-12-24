actor Main
  new create(env: Env) =>
    let f = {[A](x': A) =>
      iftype A <: U8 then
        let z = x'
        None
      end}
    f[U8](0)