primitive P
  new create[B: Any val](b: B) => None
  fun @result(): U32 => 4
actor Main
  new create(env: Env) => None
  fun @runtime_override_defaults(rto: RuntimeOptions) =>
    P.create[U8](U8(1)).result()