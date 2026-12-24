actor Main
  new create(env: Env) =>
    let x: @{()} = @{()(env) => None}