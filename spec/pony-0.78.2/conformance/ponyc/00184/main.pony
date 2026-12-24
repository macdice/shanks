actor Main
  fun f(n: U8): U8 => n
  new create(env: Env) =>
    let x: U8 = f(return)