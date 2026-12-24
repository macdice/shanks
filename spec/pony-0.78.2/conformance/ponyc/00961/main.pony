type R is (None | Array[R])
class Holder[T: R #read]
  let value: T
  new create(v: T) => value = v
actor Main
  new create(env: Env) =>
    let h: Holder[R] = Holder[R](None)