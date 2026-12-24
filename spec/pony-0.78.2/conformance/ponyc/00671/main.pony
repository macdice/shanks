class val Cell[X: Any #share]
  let value: X
  new val create(v: X) => value = v
class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share]
    (p_a_cell_a_u8:
       Pair[A, (Cell[A] val | U8)],
     p_string_cell_i32_u8:
       Pair[String val, (Cell[I32] val | U8)])