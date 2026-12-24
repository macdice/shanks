actor Main
  var aStr: String = "help"
  new create(env: Env) =>
    aStr = xx()
  fun xx(): String =>
    astr // Undefined, suggest aStr
