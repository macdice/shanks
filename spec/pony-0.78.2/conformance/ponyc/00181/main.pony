actor Main
  new create(env: Env) =>
    try
      let x: U8 = match error
      | let y: U8 => y
      | let z: U16 => U8(0)
      else U8(0) end
    end