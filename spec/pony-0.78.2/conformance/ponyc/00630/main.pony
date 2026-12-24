class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait val Left[A: Any #share]
  fun left_value(): A
trait val Right[A: Any #share]
  fun right_value(): A
class val Cons[A: Any #share] is (Left[A] & Right[A])
  let _v: A
  new val create(v: A) => _v = v
  fun left_value(): A => _v
  fun right_value(): A => _v
interface Test
  fun z[A: Any #share, B: Any #share]
    (cons_a: Cons[A],
     left_wrap_b: Left[Wrap[B] val] val,
     right_wrap_b: Right[Wrap[B] val] val)