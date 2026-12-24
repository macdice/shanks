actor Main
  new create(env: Env) =>
    let a: I128 = I128.min_value() >> 0x1_0000_0000_0000_0001
    env.out.print(a.string())