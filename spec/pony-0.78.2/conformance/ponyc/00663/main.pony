class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: (U8 | String val)]
    (p_aa: Pair[A, A],
     p_u8_string: Pair[U8, String val])