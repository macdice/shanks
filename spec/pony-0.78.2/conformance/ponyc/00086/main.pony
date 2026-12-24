actor Main
  new create(env: Env) =>
    let b = apply(true)
    b as Bool
  fun ref apply(s: String): (Bool | None) =>
    true