class val Wrap[A: Any #share]
  let _value: A
  new val create(v: A) => _value = v
  fun value(): A => _value
interface val I[A: Any #share]
  fun value(): A
  fun display(): String val
class val Cons[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun value(): A => _v
  fun display(): String val => "x"
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A], i_wrap_b: I[Wrap[B] val] val)