trait T1
trait T2
type T3 is (T1 | T2)

actor Main
  new create(e: Env) =>
    object is T3 end