class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val T[A: Any #share]
  fun get_value(): A
trait val U[A: Any #share]
  fun other(): A
class val Cons[A: Any #share] is T[A]
  let _v: A
  new val create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A], t_wrap_b: T[Wrap[B] val] val,
     t_u8: T[U8] val, cons_u8: Cons[U8],
     u_wrap_b: U[Wrap[B] val] val)