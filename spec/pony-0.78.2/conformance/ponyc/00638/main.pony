primitive Foo
primitive Bar
class val C1[A: Any #share]
  let value: A
  new val create(v: A) => value = v
interface Test
  fun z[A: U16]
    (c1_left: C1[(Foo | A)], c1_right: C1[(Bar | U8)])