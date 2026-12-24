class Inner
  let value: U32 = 42
type AliasInner is Inner
actor Main
  new create(env: Env) =>
    let x: AliasInner = Inner
    let v = x.value