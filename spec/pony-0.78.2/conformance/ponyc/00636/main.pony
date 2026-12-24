primitive P1
actor A1
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[Ac: String val, Bp: U8, Cp: P1, Ea: A1 tag]
    (c1_class_str: C1[Ac], c1_prim_u8: C1[Bp],
     c1_prim_p1: C1[Cp], c1_actor: C1[Ea])