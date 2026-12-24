actor Main
  var _s: (String | None)
  new create(env: Env) =>
    _s = repeat
      _s = None
      break _s
    until true else
      None
    end