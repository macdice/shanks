actor Main
  new create(env: Env) =>
    if true then
      (var a, let _) = test()
    end
  fun test(): (U32, U32) =>
    (1, 2)
