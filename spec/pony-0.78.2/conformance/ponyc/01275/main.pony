trait T1
  fun f()
class C1 is T1
  fun f() => None
interface Test
  fun z(c1iso: C1 iso, c1ref: C1 ref, c1val: C1 val,
    c1box: C1 box, c1tag: C1 tag,
    t1iso: T1 iso, t1ref: T1 ref, t1val: T1 val,
    t1box: T1 box, t1tag: T1 tag)