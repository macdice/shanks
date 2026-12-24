type Tree is (None | Array[Tree])
class Walker
  fun walk(t: Tree): None =>
    None
actor Main
  new create(env: Env) =>
    let t: Tree = None
    Walker.walk(t)