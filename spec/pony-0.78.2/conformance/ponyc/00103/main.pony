primitive Callable
  fun apply(x: U64, fn: {(U64): U64} val): U64 => fn(x)
actor Main
  new create(env: Env) =>
    let callable = Callable
    callable(0, {(x) => x + 1 })