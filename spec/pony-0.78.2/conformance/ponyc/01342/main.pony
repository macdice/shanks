primitive Bar
  fun foo[A: Any val](f: {(A): A} val) => None
actor Main
  new create(env: Env) =>
    Bar.foo({(x: U8): U8 => x})
