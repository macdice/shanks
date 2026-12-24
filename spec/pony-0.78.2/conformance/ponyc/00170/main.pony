actor Main
  fun maybe_error(dont_err: Bool = false) ? =>
    if dont_err then
      return
    else
      error
    end
  new create(env: Env) =>
    try maybe_error()? end