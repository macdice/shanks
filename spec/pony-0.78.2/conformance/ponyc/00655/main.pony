primitive P
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share]
    (c1_pair: C1[(P, A)], c1_triple: C1[(P, A, U8)])