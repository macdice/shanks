primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test
  fun apply() =>
    let f1: (Fn, U8) = ({(_, _) => Z }, 0)
    let f2: (X | (Fn, U8)) = ({(_, _) => Z }, 0)
    let f3: this->(Fn, U8) = ({(_, _) => Z }, 0)