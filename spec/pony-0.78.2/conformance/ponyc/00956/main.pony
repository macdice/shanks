struct InnerStruct
  var x: U32 = 0
type AliasA is AliasB
type AliasB is InnerStruct
struct Outer
  embed inner: AliasA
  new create() =>
    inner = InnerStruct
actor Main
  new create(env: Env) =>
    let o = Outer