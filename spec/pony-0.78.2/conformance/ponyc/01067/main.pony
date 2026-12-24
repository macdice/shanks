class A
actor Main
  new create(env: Env) =>
    None
  fun good(): (A ref & A val) =>
    recover A end
