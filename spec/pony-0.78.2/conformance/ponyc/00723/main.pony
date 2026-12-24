actor Tag3
  new create() => None
actor Main
  new create(env: Env) => None
  fun bar[F: (String ref | Tag3 tag)]() =>
    object val end
