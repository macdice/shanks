actor Main
  fun a(): U32 =>
    while true do
      break 5
    else
      return 6
    end
    7
  new create(env: Env) =>
    a()