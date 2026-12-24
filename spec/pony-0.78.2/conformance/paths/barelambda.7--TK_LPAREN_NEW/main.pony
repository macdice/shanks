// path: barelambda/7 skip TK_LPAREN_NEW
actor Main
  new create(env: Env) =>
    let x: None = None
    @{
( ) => x }
