actor Main
  new create(env: Env) =>
    object is T end
trait T
  fun apply(n: I32): Bool =>
    n == 0
