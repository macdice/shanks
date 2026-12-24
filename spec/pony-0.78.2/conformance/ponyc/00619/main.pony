class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: I32 val]
    (c1_a: C1[A], c1_string: C1[String val])