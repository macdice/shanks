class A
  new create() => None
actor Main
  new create(env: Env) =>
    let x: ((None, None) | (A iso, None)) =
      if false then
        (None, None)
      else
        recover (A, None) end
      end