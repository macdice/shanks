type Tree is (None | Array[Tree])
class Sink
  fun take(t: Tree iso) => None
actor Main
  new create(env: Env) =>
    let v: Tree val = None
    Sink.take(v)