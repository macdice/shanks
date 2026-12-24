primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply(u: U8): Fn =>
    if u == 1 then return {iso(x: X, y: Y): Z => Z } iso end
    if u == 2 then return {iso(x: X, y: Y): Z => Z } end
    if u == 3 then return {(x: X, y: Y): Z => Z } end
    if u == 4 then return {(x: X, y: Y) => Z } end
    if u == 5 then return {(x: X, y) => Z } end
    if u == 6 then return {(x, y) => Z } end
    {(_, _) => Z }