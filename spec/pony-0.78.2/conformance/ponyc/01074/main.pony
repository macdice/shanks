class A
actor Main
  new create(env: Env) =>
    let x: (A ref & A val) = recover A end
