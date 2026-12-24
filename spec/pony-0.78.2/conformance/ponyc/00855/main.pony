actor Main
  new create(env: Env) =>
    match env
    | tally: 1 => tally
    end