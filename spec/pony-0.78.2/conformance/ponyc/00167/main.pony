actor Main
  fun a() =>
    repeat
      break
    until true
    else
      return
    end
  new create(env: Env) =>
    a()