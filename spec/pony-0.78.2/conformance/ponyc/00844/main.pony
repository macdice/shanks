actor Main
  new create(env: Env) =>
    let a: I32 = 5
    /* multi
    line
    comment */ let b: I32 = 6
    env.out.print((a + b).string())