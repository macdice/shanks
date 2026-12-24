primitive P
  fun @get[B: Any val = U8](b: B): U32 => 4
actor Main
  new create(env: Env) => None
  fun @runtime_override_defaults(rto: RuntimeOptions) =>
    P.get(U8(1))