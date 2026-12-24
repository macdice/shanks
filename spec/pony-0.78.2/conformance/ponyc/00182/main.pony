actor Main
  new create(env: Env) =>
    try let x: U8 = match U8(1) | let y: U8 if error => y else U8(0) end end