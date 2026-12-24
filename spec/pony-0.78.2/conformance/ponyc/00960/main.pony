type R is (None | Array[R])
class Box[T: Any #read]
  let value: T
  new create(v: T) => value = v
actor Main
  new create(env: Env) =>
    let r: R = None
    let b: Box[R] = Box[R](r)