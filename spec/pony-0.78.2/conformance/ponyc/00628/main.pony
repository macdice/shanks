class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val T[A: Any #share]
  fun get_value(): A
class ref Cons[A: Any #share] is T[A]
  let _v: A
  new ref create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A] ref, t_wrap_b: T[Wrap[B] val] val)