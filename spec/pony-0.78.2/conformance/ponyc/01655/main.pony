actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      error
    until true else
      _s = None
    end