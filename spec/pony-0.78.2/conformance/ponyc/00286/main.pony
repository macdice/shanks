class C
  fun ref x() => None
  fun apply() =>
    let i: C iso = C
    let i2: C iso = i.>x()
    let t: C trn = C
    let t2: C trn = t.>x()