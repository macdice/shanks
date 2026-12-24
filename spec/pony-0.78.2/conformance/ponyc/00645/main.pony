primitive P
primitive Q
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share] (c1_qa: C1[(Q | A)], c1_p: C1[P])