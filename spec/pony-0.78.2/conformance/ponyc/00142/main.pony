actor Main
  new create(env: Env) =>
    let x: String iso = recover iso String end
    match consume x
    | let y: String iso => None
    end