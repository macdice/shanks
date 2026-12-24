class A
actor Main
  new create(env: Env) =>
    let x: A iso^ = recover A end
