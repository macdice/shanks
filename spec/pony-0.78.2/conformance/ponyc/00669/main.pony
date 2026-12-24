primitive P
class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (p_a_union_a_u8: Pair[A, (A | U8)],
     p_string_union_i32_u8: Pair[String val, (I32 | U8)],
     p_string_union_string_u8: Pair[String val, (String val | U8)],
     p_a_isect_a_any: Pair[A, (A & Any val)],
     p_string_isect_i32_any: Pair[String val, (I32 & Any val)])