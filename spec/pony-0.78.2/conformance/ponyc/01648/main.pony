actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      if true then break end
      _s = None
    until true else
      None
    end