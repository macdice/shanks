interface val MyFunc[A: Any #share, B: Any #share]
  fun apply(a: A): B
class val Wrap[A: Any #share]
  let _value: A
  new val create(v: A) => _value = v
interface val UserMapper[A: Any #share]
  fun map_it[B: Any #share](f: MyFunc[A, B]): B
class val Box[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun map_it[B: Any #share](f: {(A): B} val): B => f(_v)
interface Test
  fun z[A: Any #share, B: Any #share]
    (box_a: Box[A], user_mapper_wrap_b: UserMapper[Wrap[B] val] val,
     box_u8: Box[U8], user_mapper_wrap_u8: UserMapper[Wrap[U8] val] val)