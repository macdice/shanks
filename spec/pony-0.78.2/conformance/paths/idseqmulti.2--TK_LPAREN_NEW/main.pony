// path: idseqmulti/2 skip TK_LPAREN_NEW
actor Main
  new create(env: Env) =>
    let x: None = None
    for
( y ) in x do x end
