class Foo
type FA is Foo
actor Main
  new create(env: Env) =>
    let y = FA.create()
    FA.create() is y