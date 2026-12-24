class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val C2[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Any #share, B: Any #share]
    (c1_a: C1[A], c1_wrap_b: C1[Wrap[B] val], c1_u8: C1[U8],
     c1_wrap_u8: C1[Wrap[U8] val], c1_wrap_a: C1[Wrap[A] val],
     c1_wrap_wrap_b: C1[Wrap[Wrap[B] val] val],
     c2_a: C2[A])