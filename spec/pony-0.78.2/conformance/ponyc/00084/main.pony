class trn Foo
actor Main
  let foo: (Foo|None) = Foo
  new create(env: Env) => None
  fun ref apply() ? =>
    (foo as Foo trn)