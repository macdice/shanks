class L[A]
class R[A]
class Wrap[A]
  let a: (Wrap[L[A]] | None) = None
  let b: (Wrap[R[A]] | None) = None
actor Main
  new create(env: Env) =>
    Wrap[U8]