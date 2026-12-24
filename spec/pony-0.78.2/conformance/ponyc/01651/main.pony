actor Main
  var _s: (String | None)
  new create(env: Env) =>
    repeat
      _s = None
      if true then
        break
      else
        continue
      end
    until true else
      None
    end