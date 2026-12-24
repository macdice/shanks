primitive P1
primitive P2
primitive P3
primitive P4
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: (P1 | P2), B: (P2 | P3), D: (P3 | P4)]
    (c1_a: C1[A], c1_b: C1[B], c1_d: C1[D])