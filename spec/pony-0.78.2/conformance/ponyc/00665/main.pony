interface val I[A: Any #share, B: Any #share]
  fun first(): A
  fun second(): B
class val Cons[A: Any #share] is I[A, A]
  let _v: A
  new val create(v: A) => _v = v
  fun first(): A => _v
  fun second(): A => _v
interface Test
  fun z[A: Any #share]
    (cons_a: Cons[A],
     i_string_u8: I[String val, U8] val)