actor Main
  var _s: (String | None)
  new create(env: Env) =>
    try
      _s = errors()?
    end
  fun tag errors(): String ? =>
    if true then
      error
    else
      ""
    end