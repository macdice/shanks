actor Main
  new create(env: Env) =>
    match env
    | let tally: U64 => tally