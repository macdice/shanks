primitive P
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share]
    (c1_a: C1[(P | A)], c1_p_u8: C1[(P | U8)])