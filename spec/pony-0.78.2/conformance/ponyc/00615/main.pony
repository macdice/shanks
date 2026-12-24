class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
type WrapAlias[X: Any #share] is Wrap[X] val
interface Test
  fun z[A: Any #share, B: Any #share]
    (c1_a: C1[A], c1_wrap_alias_b: C1[WrapAlias[B]])