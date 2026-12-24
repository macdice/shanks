class val Cell[X: Any #share]
  let value: X
  new val create(v: X) => value = v
class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (cell_pair_aa: Cell[Pair[A, A]],
     cell_pair_string_u8: Cell[Pair[String val, U8]])