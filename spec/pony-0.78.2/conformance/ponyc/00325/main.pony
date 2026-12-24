actor Sink
  be take(x: U64) => None
actor Main
  new create(env: Env) =>
    let s = Sink
    s.take(1)
    s.take(2)
    s.take(3)
    s.take(4)