primitive P
  new create[B: Any val](b: B) => None
primitive Q
  new create[B: Any val = U8](b: B) => None
actor Main
  new create(env: Env) =>
    let y = P.create[U8](U8(1))
    P.create[U8](U8(1)) is y
    let z = Q.create(U8(1))
    Q.create(U8(1)) is z