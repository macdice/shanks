actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      if true then
        _s = None
        break
      end
    until true else
      None
    end