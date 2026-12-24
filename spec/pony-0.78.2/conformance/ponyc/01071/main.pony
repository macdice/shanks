class A
actor Main
  let x: (A ref & A val) = recover A end
  new create(env: Env) =>
    None
