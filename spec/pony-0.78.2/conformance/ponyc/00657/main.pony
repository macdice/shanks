class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (p_aa: Pair[A, A],
     p_string_u8: Pair[String val, U8],
     p_string_string: Pair[String val, String val])