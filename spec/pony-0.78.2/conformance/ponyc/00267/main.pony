actor Main
  new create(env: Env) =>
    foo[@{()}]()
  fun foo[A]() => None