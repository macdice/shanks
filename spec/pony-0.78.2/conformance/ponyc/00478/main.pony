primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
primitive Test
  fun test(fn: Fn) => None
  fun apply() =>
    test(where fn = {iso(x: X, y: Y): Z => Z } iso)
    test(where fn = {iso(x: X, y: Y): Z => Z })
    test(where fn = {(x: X, y: Y): Z => Z })
    test(where fn = {(x: X, y: Y) => Z })
    test(where fn = {(x: X, y) => Z })
    test(where fn = {(x, y) => Z })
    test(where fn = {(_, _) => Z })