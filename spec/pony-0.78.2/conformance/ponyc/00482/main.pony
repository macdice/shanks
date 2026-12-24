primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun f1(): Fn => {iso(x: X, y: Y): Z => Z } iso
  fun f2(): Fn => {iso(x: X, y: Y): Z => Z }
  fun f3(): Fn => {(x: X, y: Y): Z => Z }
  fun f4(): Fn => {(x: X, y: Y) => Z }
  fun f5(): Fn => {(x: X, y) => Z }
  fun f6(): Fn => {(x, y) => Z }
  fun f7(): Fn => {(_, _) => Z }