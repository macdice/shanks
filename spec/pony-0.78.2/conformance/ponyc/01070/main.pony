class A
actor Main
  embed x: A iso^ = recover A end
  new create(env: Env) =>
    None
