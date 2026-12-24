trait val T[A: Any #share, B: Any #share]
  fun first(): A
  fun second(): B
class val Cons[A: Any #share] is T[A, (A | U8)]
  let _v: A
  new val create(v: A) => _v = v
  fun first(): A => _v
  fun second(): (A | U8) => _v
interface Test
  fun z[A: Any #share]
    (cons_a: Cons[A],
     t_string_union_i32_u8: T[String val, (I32 | U8)] val)