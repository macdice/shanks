actor Main
  fun a(): U32 =>
    repeat
      break 5
    until true
    else
      return 6
    end
    7
  new create(env: Env) =>
    a()