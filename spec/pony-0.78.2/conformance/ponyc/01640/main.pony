actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      _s = None
    until true end