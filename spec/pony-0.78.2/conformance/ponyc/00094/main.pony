primitive P1
primitive P2
actor Main
  new create(env: Env) => apply(None)
  fun apply(p': (P1 | P2 | None)) =>
    match p'
    | None => None
    | let p: (P1 | P2) => None
    end