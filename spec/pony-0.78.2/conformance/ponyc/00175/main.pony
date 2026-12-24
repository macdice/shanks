actor Main
  fun a() ? =>
    if true then
      return
    else
      error
    end
    let x: U32 = 42
  new create(env: Env) =>
    try a()? end