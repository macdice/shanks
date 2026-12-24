class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val T[A: Any #share]
  fun get_value(): A
class val Cons[A: Any #share] is T[A]
  let _v: A
  new val create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: Any #share]
    (cons_a: Cons[A], t_wrap_a: T[Wrap[A] val] val,
     t_wrap_wrap_a: T[Wrap[Wrap[A] val] val] val)