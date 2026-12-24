class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share, B: I32, C: Any #share]
    (p_aa: Pair[A, A],
     p_string_b: Pair[String val, B],
     p_string_c: Pair[String val, C])