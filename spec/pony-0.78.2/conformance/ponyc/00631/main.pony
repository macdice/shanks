trait val T[A: Any #share]
  fun get_value(): A
class val Cons[A: I32 val] is T[A]
  let _v: A
  new val create(v: A) => _v = v
  fun get_value(): A => _v
interface Test
  fun z[A: I32 val]
    (cons_a: Cons[A], t_string: T[String val] val)