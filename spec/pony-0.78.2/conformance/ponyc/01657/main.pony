class C
actor Main
  new create(env: Env) =>
    let a: C iso = C
    let b: C val = C
    if (consume a) is b then None end