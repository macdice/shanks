primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply() =>
    {()(fn: Fn = {iso(x: X, y: Y): Z => Z } iso) => None }
    {()(fn: Fn = {iso(x: X, y: Y): Z => Z }) => None }
    {()(fn: Fn = {(x: X, y: Y): Z => Z }) => None }
    {()(fn: Fn = {(x: X, y: Y) => Z }) => None }
    {()(fn: Fn = {(x: X, y) => Z }) => None }
    {()(fn: Fn = {(x, y) => Z }) => None }
    {()(fn: Fn = {(_, _) => Z }) => None }