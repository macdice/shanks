class Bar
  new val create() => None
actor Main
  new create(env: Env) =>
    let mk = Bar~create()
    let b = mk()