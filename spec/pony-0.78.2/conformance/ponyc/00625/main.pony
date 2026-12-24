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
  fun z[A: Any #share]
    (cons_a: Cons[A], i_wrap_a: I[Wrap[A] val] val,
     i_wrap_wrap_a: I[Wrap[Wrap[A] val] val] val)