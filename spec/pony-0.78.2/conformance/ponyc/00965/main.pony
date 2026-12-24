type Tree is (None | Array[Tree])
class Sink
  fun take(t: Tree box) => None
actor Main
  new create(env: Env) =>
    let r: Tree ref = Array[Tree]
    Sink.take(r)