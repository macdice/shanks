primitive P
primitive Q
trait val Named
  fun name(): String
trait val Aged
  fun age(): U32
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: I32]
    (c1_union: C1[(P | Q | A)],
     c1_isect: C1[(Named val & Aged val)])