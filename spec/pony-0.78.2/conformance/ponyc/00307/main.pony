actor Main
  new create(env: Env) =>
    let x: (U64 | None) = U64(1)
    match x
    | let n: U64 => None
    end