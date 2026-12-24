type A is (None | Array[box->A])
actor Main
  new create(env: Env) =>
    None