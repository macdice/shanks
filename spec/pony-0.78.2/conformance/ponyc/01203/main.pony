actor Main
  var _aStr: String = "help"
  new create(env: Env) =>
    _aStr = xx()
  fun xx(): String =>
    aStr // Undefined suggest _aStr
