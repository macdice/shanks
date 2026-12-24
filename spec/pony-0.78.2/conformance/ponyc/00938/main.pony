class C
  new create() =>
    None
type Foo is Bar
type Bar is C
actor Main
  new create(env: Env) =>
    let c: Foo = Foo