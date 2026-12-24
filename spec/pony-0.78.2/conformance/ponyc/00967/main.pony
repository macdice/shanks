type Wrap[A] is Array[A]
type R is (None | Wrap[R])
class Sink
  fun take(t: R iso) => None
actor Main
  new create(env: Env) =>
    let v: R val = None
    Sink.take(v)