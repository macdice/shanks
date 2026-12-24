actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      None
    until true else
      _s = None
    end