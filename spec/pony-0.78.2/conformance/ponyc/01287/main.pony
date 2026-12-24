trait tag T
  fun tag foo()
actor A is T
  be foo() => None
interface Test
  fun z(t: T, a: A)