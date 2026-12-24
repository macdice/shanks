actor Main
  new create(env: Env) =>
    let a: (U8 | @{()}) = @{() => None}