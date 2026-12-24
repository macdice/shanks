primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply(): Array[Fn] =>
    [as Fn:
      {iso(x: X, y: Y): Z => Z } iso
      {iso(x: X, y: Y): Z => Z }
      {(x: X, y: Y): Z => Z }
      {(x: X, y: Y) => Z }
      {(x: X, y) => Z }
      {(x, y) => Z }
      {(_, _) => Z }
    ]