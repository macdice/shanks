class val Wrap[A: Any #share]
  let value: A
  new val create(v: A) => value = v
trait tag T[A: Any #share]
  be do_thing()
trait val P[A: Any #share]
  fun label(): U64
actor ActorCons[A: Any #share] is T[A]
  let _v: A
  new create(v: A) => _v = v
  be do_thing() => None
primitive PrimCons[A: Any #share] is P[A]
  fun label(): U64 => 0
interface Test
  fun z[A: Any #share, B: Any #share]
    (actor_cons_a: ActorCons[A],
     t_wrap_b: T[Wrap[B] val] tag,
     prim_cons_a: PrimCons[A],
     p_wrap_b: P[Wrap[B] val] val)