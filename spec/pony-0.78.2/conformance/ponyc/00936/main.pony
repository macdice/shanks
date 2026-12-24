type Tree is (None | Array[Tree])
class Holder
  var t: Tree
  new create() =>
    t = None
actor Main
  new create(env: Env) =>
    let h: Holder = Holder
    let value: Tree = h.t