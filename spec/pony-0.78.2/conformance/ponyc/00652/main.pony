class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[Astr: String val, Ai: I32]
    (c1_left: C1[(Astr | U8)],
     c1_right: C1[(Ai | U8)])