actor Main
  new create(env: Env) => None
  fun bar[F: (U32 val | String ref)]() =>
    object val end
