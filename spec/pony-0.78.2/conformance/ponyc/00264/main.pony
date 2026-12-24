actor Main
  new create(env: Env) =>
    let concrete_bare = @{() => None}
    let concrete_nonbare = {() => None}
    let interface_bare: @{()} = concrete_bare
    let interface_nonbare: {()} val = concrete_nonbare