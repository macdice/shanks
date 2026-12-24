trait X[A: X[A] box]
  fun apply[B: X[B] box](a: B) =>
    None
  fun f() =>
    apply[X[A]](this)
class C is X[C box]
actor Main
  new create(env: Env) => None