class A
actor Main
  var x: A iso^ = recover A end
  new create(env: Env) =>
    None
