actor Main
  new create(env: Env) =>
    let x: @{()} = this~foo()
  fun @foo() => None