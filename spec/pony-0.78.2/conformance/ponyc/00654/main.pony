primitive P
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: I32]
    (c1_pa: C1[(P, A)], c1_pstring: C1[(P, String val)])