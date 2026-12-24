actor Main
  new create(env: Env) =>
    let a: U128 = 1 << 0x1_0000_0000_0000_0005
    env.out.print(a.string())