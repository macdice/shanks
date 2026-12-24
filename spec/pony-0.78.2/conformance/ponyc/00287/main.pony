class C
  new iso create() => None
  new trn trn_create() => None
  fun ref x() => None
  fun apply() =>
    let i: C iso = C.>x()
    let t: C trn = C.trn_create().>x()