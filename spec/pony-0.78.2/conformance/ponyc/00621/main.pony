struct SGen[A: Any #share]
  let value: A
  new create(v: A) => value = v
interface Test
  fun z[A: Any #share, B: Any #share, I: I32 val]
    (s_a: SGen[A], s_b: SGen[B], s_u8: SGen[U8], s_i32: SGen[I32],
     s_i: SGen[I], s_string: SGen[String val])