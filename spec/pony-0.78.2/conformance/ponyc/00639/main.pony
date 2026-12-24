primitive P
primitive Q
primitive R
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z (c1_pq: C1[(P | Q)], c1_pqr: C1[(P | Q | R)])