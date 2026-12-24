actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      if true then break end
      _s = None
      break
    until true else
      None
    end