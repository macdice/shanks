interface val TotalMapper[A: Any #share]
  fun map_it[B: Any #share](f: {(A): B} val): B
class val PartialBox[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun map_it[B: Any #share](f: {(A): B ?} val): B ? => f(_v)?
interface Test
  fun z[A: Any #share]
    (pbox_a: PartialBox[A],
     total_a: TotalMapper[A] val)