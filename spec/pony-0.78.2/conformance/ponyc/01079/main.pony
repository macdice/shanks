class A
actor Main
  new create(env: Env) =>
    var x: A iso^ = recover A end
