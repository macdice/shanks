actor Main
  new create(env: Env) =>
    try repeat break 3 until false else error end end