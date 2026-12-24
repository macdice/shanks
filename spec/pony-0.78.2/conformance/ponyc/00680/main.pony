interface val Applier[A: Any #share]
  fun apply_it(f: {(A): U8} val): U8
class val Doer[A: Any #share]
  let _v: A
  new val create(v: A) => _v = v
  fun apply_it(f: {(A): U8} val): U8 => f(_v)
interface Test
  fun z[X: Any #share]
    (doer_x: Doer[X], applier_x: Applier[X] val)