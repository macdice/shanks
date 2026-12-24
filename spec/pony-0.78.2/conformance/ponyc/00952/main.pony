type A is (None | Array[A] val)
actor Main
  new create(env: Env) =>
    let x: A = None
    match x
    | None => None
    | let arr: Array[A] val => None
    end