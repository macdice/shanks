class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val Top[A: Any #share]
  fun top_value(): A
trait val Mid[A: Any #share] is Top[A]
class val Cons[A: Any #share] is Mid[A]
  let _v: A
  new val create(v: A) => _v = v
  fun top_value(): A => _v
class val Other[A: Any #share] is Mid[A]
  let _v: A
  new val create(v: A) => _v = v
  fun top_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A], top_wrap_b: Top[Wrap[B] val] val,
     other_u8: Other[U8], top_wrap_u8: Top[Wrap[U8] val] val)