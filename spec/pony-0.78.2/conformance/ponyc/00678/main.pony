class val Wrap[A: Any #share]
  let _value: A
  new val create(v: A) => _value = v
  fun value(): A => _value
interface val I[A: Any #share]
  fun get[X: Any #share](key: X): A
class val Store[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun get[X: Any #share](key: X): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (store_a: Store[A], i_wrap_b: I[Wrap[B] val] val,
     store_u8: Store[U8], i_wrap_u8: I[Wrap[U8] val] val)