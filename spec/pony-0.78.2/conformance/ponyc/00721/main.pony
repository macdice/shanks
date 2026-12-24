actor Tag1
  new create() => None
actor Main
  new create(env: Env) => None
  fun bar[F: (U32 val | Tag1 tag)]() =>
    object val end
