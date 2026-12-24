actor Main
  fun a() ? =>
    try
      error
    else
      error
    end
  new create(env: Env) =>
    try a()? end