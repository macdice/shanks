class X
  fun gimme(iso_lambda: {(None): None} iso) =>
    None

class Y
class UseX
  fun doit() =>
    let y: Y ref = Y
    X.gimme({(x: None) => y.size() })