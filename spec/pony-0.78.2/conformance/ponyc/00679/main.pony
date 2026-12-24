class val Wrap[A: Any #share]
  let _value: A
  new val create(v: A) => _value = v
  fun value(): A => _value
interface val Mapper[A: Any #share]
  fun map_it[B: Any #share](f: {(A): B} val): B
class val Box[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun map_it[B: Any #share](f: {(A): B} val): B => f(_v)
interface Test
  fun z[A: Any #share, B: Any #share]
    (box_a: Box[A], mapper_wrap_b: Mapper[Wrap[B] val] val,
     box_u8: Box[U8], mapper_wrap_u8: Mapper[Wrap[U8] val] val)