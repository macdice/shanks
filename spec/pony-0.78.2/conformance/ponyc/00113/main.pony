class C
trait X
class ExpectX[T: X]
  fun trigger(arg: Iterator[T]) =>
    None
actor Main
  new create(env: Env) =>
    ExpectX[C].trigger([C; C].values())