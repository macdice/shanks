actor Main
  new create(env: Env) =>
    let x: @{()} = this~foo(42)
  fun @foo(x: U8) => None