class A
class Extract
  var a: A trn = A
  fun ref extract_trn(): A trn^ =>
    a = A
actor Main
  new create(env: Env) =>
    let bad = recover trn Extract end
    let a_trn: A trn = bad.extract_trn()
