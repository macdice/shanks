interface I[A]
  fun f(): I[I[A]] => this
actor Main
  new create(env: Env) => None
