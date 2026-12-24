class C
primitive P
  fun apply(x: (C val, C ref)) =>
    let x': Any box = consume x