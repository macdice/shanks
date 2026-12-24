class A
actor Main
  let x: A iso^ = recover A end
  new create(env: Env) =>
    None
