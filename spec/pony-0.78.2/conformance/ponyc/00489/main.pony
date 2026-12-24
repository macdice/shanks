primitive X
primitive Y
primitive Z
type Fn is FnGeneric[X, Y, Z]
interface iso FnGeneric[A, B, C]
  fun iso apply(a: A, b: B): C
class Test
  fun apply() =>
    let f1: (Fn, U8) = ({(_, _) => Z }, 0)
    let f2: (X | (Fn, U8)) = ({(_, _) => Z }, 0)
    let f3: this->(Fn, U8) = ({(_, _) => Z }, 0)