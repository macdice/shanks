class C
  new iso create() => None
  new trn trn_create() => None
  fun tag x(c: C ref) => None
  fun box y(c: C ref) => None
  fun apply() =>
    let r: C ref = C
    let i: C iso = C.>x(r)
    let t: C trn = C.trn_create().>y(r)