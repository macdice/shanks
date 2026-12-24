class A
  new ref create() =>
    None
actor Main
  new create(env: Env) =>
    var a_iso: A iso = A
