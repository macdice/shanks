primitive P
struct val SGen[A: Any #share]
  let value: A
  new create(v: A) => value = v
interface Test
  fun z[A: Any #share]
    (s_p_a: SGen[(P | A)], s_p_u8: SGen[(P | U8)])