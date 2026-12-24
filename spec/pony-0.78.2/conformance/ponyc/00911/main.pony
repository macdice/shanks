class A
class Extract
  var a: A trn = A
  fun ref extract_box(): A box =>
    a
actor Main
  new create(env: Env) =>
    let good = recover trn Extract end
    let a_box: A box = good.extract_box()
