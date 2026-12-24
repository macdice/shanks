class Bad
  fun bad() =>
    let a: String iso = recover iso String end
    match a
    | let a': String iso => None
    end