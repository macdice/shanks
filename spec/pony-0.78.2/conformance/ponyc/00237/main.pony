class Foo
  new create[B: Any val](b: B) => None
actor Main
  new create(env: Env) => None
  fun @runtime_override_defaults(rto: RuntimeOptions) =>
    Foo.create[U8](U8(1))