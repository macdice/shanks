primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply(
    f1: Fn = {iso(x: X, y: Y): Z => Z } iso,
    f2: Fn = {iso(x: X, y: Y): Z => Z },
    f3: Fn = {(x: X, y: Y): Z => Z },
    f4: Fn = {(x: X, y: Y) => Z },
    f5: Fn = {(x: X, y) => Z },
    f6: Fn = {(x, y) => Z },
    f7: Fn = {(_, _) => Z })
  => None
