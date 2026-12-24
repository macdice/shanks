class val Cell[X: Any #share]
  let value: X
  new val create(v: X) => value = v
interface Test
  fun z[A: Any #share]
    (cell_tuple_aa: Cell[(A, A)],
     cell_tuple_string_u8: Cell[(String val, U8)])