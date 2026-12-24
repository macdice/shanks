class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val Base[A: Any #share]
  fun get_value(): A
type BaseAlias[X: Any #share] is Base[X] val
class val Cons[A: Any #share] is BaseAlias[A]
  let _v: A
  new val create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A], base_wrap_b: Base[Wrap[B] val] val)