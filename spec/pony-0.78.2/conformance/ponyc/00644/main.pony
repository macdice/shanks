primitive P
primitive Q
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share, Aq: (P | Q)]
    (c1_p_a: C1[(P | A)], c1_p: C1[P],
     c1_q_aq: C1[(Q | Aq)], c1_q: C1[Q])