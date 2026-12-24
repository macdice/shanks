class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (p_a_wrap_a: Pair[A, Wrap[A] val],
     p_string_wrap_string: Pair[String val, Wrap[String val] val],
     p_string_wrap_u8: Pair[String val, Wrap[U8] val])