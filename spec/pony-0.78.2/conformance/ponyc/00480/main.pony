primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply() =>
    let f1: Fn = {iso(x: X, y: Y): Z => Z } iso
    let f2: Fn = {iso(x: X, y: Y): Z => Z }
    let f3: Fn = {(x: X, y: Y): Z => Z }
    let f4: Fn = {(x: X, y: Y) => Z }
    let f5: Fn = {(x: X, y) => Z }
    let f6: Fn = {(x, y) => Z }
    let f7: Fn = {(_, _) => Z }