actor Sink
  be take(s: String) => None
actor Main
  new create(env: Env) =>
    let s = Sink
    s.take("aa")
    s.take("bbb")
    s.take("cccc")