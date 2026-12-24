class A
class Store
  var _a: A box = A
  fun ref store(a: A box) =>
    _a = a
actor Main
  new create(env: Env) =>
    let dest: Store trn = recover trn Store end
    let a_trn: A trn = A
    dest.store(consume a_trn)
