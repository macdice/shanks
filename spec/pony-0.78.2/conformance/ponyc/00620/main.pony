class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
type WrapAlias[X: Any #share] is Wrap[X] val
primitive P
trait val P1
interface Test
  fun z[A: Any #share, B: Any #share]
    (c1_a: C1[A], c1_wrap_a: C1[Wrap[A] val],
     c1_wrap_wrap_a: C1[Wrap[Wrap[A] val] val],
     c1_wrap_alias_a: C1[WrapAlias[A]],
     c1_wrap_wrap_alias_a: C1[Wrap[WrapAlias[A]] val],
     c1_union_wrap_a: C1[(P | Wrap[A] val)],
     c1_tuple_wrap_a: C1[(P, Wrap[A] val)],
     c1_isect_wrap_a: C1[(P1 & Wrap[A] val)],
     c1_union_direct_a: C1[(A | U8)],
     c1_isect_direct_a: C1[(P1 & A)],
     c1_wrap_b: C1[Wrap[B] val])