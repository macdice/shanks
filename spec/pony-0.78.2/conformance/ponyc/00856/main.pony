class Wrap[A]
  let next: (Wrap[Wrap[A]] | None) = None
actor Main
  new create(env: Env) =>
    Wrap[U8]