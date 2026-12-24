primitive P1
  fun @g() ? => error
primitive P2
  fun @g() => None
actor Main
  new create(env: Env) =>
    try P1.g()? end
    P2.g()