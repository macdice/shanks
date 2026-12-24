actor Main
  new create(env: Env) =>
    let a: ((Main, Env) | (Env, Main)) = (this, env)
    let b: ((Main | Env), (Main | Env)) = a