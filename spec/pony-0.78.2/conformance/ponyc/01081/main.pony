class A
actor Main
  new create(env: Env) =>
    None
  fun bad(a: (A ref & A val)) =>
    None
