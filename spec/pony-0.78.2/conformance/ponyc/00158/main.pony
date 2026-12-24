interface Iter[A]
  fun enum[B](): Iter[(B, A)] => this
actor Main
  new create(env: Env) => None
