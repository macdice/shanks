primitive X
primitive Y
primitive Z
class Test
  fun apply() =>
    let f1: ({iso(Y, X): Z} iso | {iso(X, Y): Z} iso) = {(_, _) => Z }