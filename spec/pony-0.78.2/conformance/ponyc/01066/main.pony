class A
actor Main
  new create(env: Env) =>
    None
  fun good(): A iso^ =>
    recover A end
