type Tree is (None | Array[Tree])
class Sink
  fun take(t: Tree val) => None
actor Main
  new create(env: Env) =>
    let i: Tree iso = recover iso Array[Tree] end
    Sink.take(i)