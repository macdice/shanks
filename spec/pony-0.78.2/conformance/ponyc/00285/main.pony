class C
  fun tag x() => None
  fun apply() =>
    let r: C ref = C
    let r2: C ref = r.>x()
    let v: C val = C
    let v2: C val = v.>x()
    let b: C box = C
    let b2: C box = b.>x()
    let t: C tag = C
    let t2: C tag = t.>x()