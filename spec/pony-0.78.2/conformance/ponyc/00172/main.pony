actor Main
  fun a(x: (U32 | String)) ? =>
    match x
    | let _: U32 => return
    | let _: String => error
    else
      error
    end
  new create(env: Env) =>
    try a(U32(1))? end