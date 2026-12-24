class iso Iso1
  new iso create() => None
actor Tag2
  new create() => None
actor Main
  new create(env: Env) => None
  fun bar[F: (Iso1 iso | Tag2 tag)]() =>
    object val end
