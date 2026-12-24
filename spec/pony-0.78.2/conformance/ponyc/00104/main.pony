class Foo
actor Main
  new create(env: Env) =>
    let x = Foo
    let y = x.create()
    x.create() is y