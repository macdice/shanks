class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share, B: Any #share,
        U: U8, I: I32]
    (c1_a: C1[A], c1_b: C1[B],
     c1_u: C1[U], c1_i: C1[I])