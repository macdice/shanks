class A
  new ref create(s: String box) =>
    None
actor Main
  new create(env: Env) =>
    let s: String val = ""
    let a_trn: A trn = A(s)
