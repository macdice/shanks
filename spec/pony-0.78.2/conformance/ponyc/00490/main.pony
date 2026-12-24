primitive X
primitive Y
primitive Z
class Test
  fun apply() =>
    let f1: ({iso(X): Z} iso | {iso(X, Y): Z} iso) = {(_, _) => Z }
    let f2: ({iso(X): Z} iso | {iso(X, Y): Z} iso) = {(_) => Z }
    let f3: ({(X, Y): Z} ref | {(X, Y): Z} val) = {(_, _) => Z } ref
    let f4: ({box(X): Z} ref | {ref(X): Z} ref) = {ref(_) => Z } ref