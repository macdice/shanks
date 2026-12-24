class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (p_aa: Pair[A, A],
     p_union_union: Pair[(U8 | I32), (U8 | I32)])