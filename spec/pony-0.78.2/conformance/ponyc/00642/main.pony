primitive P
class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share]
    (c1_a: C1[A], c1_union_wrap_a: C1[(P | Wrap[A] val)])