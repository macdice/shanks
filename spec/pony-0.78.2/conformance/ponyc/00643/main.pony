class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: I32]
    (c1_a: C1[A], c1_string_u8: C1[(String val | U8)])