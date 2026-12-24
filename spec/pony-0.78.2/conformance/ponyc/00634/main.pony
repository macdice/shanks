trait val Named
  fun name(): String
trait val Aged
  fun age(): U32
class val Both is (Named & Aged)
  fun name(): String => "x"
  fun age(): U32 => 0
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: Named val, B: Aged val]
    (c1_a: C1[A], c1_b: C1[B])