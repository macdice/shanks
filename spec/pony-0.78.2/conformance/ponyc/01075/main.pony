class A
actor Main
  new create(env: Env) =>
    var x: (A ref & A val) = recover A end
