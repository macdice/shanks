class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface val I[A: Any #share]
  fun get_value(): A
class val Cons[A: Any #share] is I[A]
  let _v: A
  new val create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A], i_wrap_b: I[Wrap[B] val] val,
     cons_u8: Cons[U8], i_wrap_u8: I[Wrap[U8] val] val)