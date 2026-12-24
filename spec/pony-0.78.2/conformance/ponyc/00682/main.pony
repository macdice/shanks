interface val NonBareMapper[A: Any #share]
  fun map_it[B: Any #share](f: {(A): B} val): B
class val BareBox[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun map_it[B: Any #share](f: @{(A): B} val): B => f(_v)
interface Test
  fun z[A: Any #share]
    (bare_a: BareBox[A],
     nonbare_a: NonBareMapper[A] val)