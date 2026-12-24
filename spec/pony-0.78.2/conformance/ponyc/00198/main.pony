actor Main
  new create(env: Env) =>
    try match (U8(1), U8(2)) | (1, (error)) => None end end