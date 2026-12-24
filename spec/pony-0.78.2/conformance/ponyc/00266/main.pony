actor Main
  new create(env: Env) =>
    let a: (U8 | @{()}) = 42
    match a
    | let _: U8 => None
    end