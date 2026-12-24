primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply(callable: {(Fn)}) =>
    callable({iso(x: X, y: Y): Z => Z } iso)
    callable({iso(x: X, y: Y): Z => Z })
    callable({(x: X, y: Y): Z => Z })
    callable({(x: X, y: Y) => Z })
    callable({(x: X, y) => Z })
    callable({(x, y) => Z })
    callable({(_, _) => Z })