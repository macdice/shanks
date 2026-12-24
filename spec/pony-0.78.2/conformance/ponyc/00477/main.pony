primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
primitive Test
  fun test(fn: Fn) => None
  fun apply() =>
    test({iso(x: X, y: Y): Z => Z } iso)
    test({iso(x: X, y: Y): Z => Z })
    test({(x: X, y: Y): Z => Z })
    test({(x: X, y: Y) => Z })
    test({(x: X, y) => Z })
    test({(x, y) => Z })
    test({(_, _) => Z })